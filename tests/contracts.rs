// `requires` and `ensures` on Granite functions (docs/proposals/VERIFICATION.md §2): they
// are parsed and type-checked, and refused when they would have an effect. Nothing checks
// them at run time yet.

use granite::compiler::{
    self, EmitOptions, NullHost, Outcome, ReplSession, eval_source_entry_with_host,
};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};

static TEST_COUNTER: AtomicUsize = AtomicUsize::new(0);

fn compile(source: &str) -> Result<PathBuf, String> {
    let id = TEST_COUNTER.fetch_add(1, Ordering::SeqCst);
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join(format!("target/contracts/{}-{id}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::copy(root.join("std/num.wisp"), dir.join("num.wisp")).unwrap();
    let src = dir.join("prog.wisp");
    std::fs::write(&src, source).unwrap();
    compiler::compile(&src, &dir.join("prog"), EmitOptions::default())
        .map(|c| c.wasm)
        .map_err(|e| format!("{e:#}"))
}

/// `source` compiles.
fn accept(source: &str) {
    if let Err(e) = compile(source) {
        panic!("{source}\n{e}");
    }
}

/// `source` is refused, with an error containing each of `wants`.
fn refuse(source: &str, wants: &[&str]) {
    let err = compile(source).expect_err(source);
    for want in wants {
        assert!(err.contains(want), "{source}\nwanted {want:?} in:\n{err}");
    }
}

/// Definitions the conditions below use.
const DEFS: &str = r#"
(record point (x s32) (y s32))
(variant shape (dot) (circle s32) (box s32 s32))
(global $count s32 mut 0)
(import host ping ((n s32)) s32)
(fn double ((n s32)) s32 (i32.add n n))
(fn all-small ((xs list<s32>) (i s32)) bool
  (if (i32.ge_s i (list-len xs)) true
    (if (i32.gt_s (list-get xs i) 9) false (all-small xs (i32.add i 1)))))
(fn bump ((n s32)) s32 (global.set $count n))
(fn sneaky ((n s32)) s32 (if (i32.eq n 0) 0 (bump n)))
(fn peek ((n s32)) s32 (i32.load n))
(fn even ((n s32)) bool (if (i32.eq n 0) true (odd (i32.sub n 1))))
(fn odd ((n s32)) bool (if (i32.eq n 0) false (even (i32.sub n 1))))
"#;

/// A function with one condition, over parameters of many types and the result `r`.
fn ensuring(condition: &str) -> String {
    format!(
        "{DEFS}(export (fn f ((n s32) (m s32) (big s64) (word u64) (byte u8) (flag bool)
             (real f64) (s string) (xs list<s32>) (p point) (sh shape) (o option<s32>))
           result<s32 string>
           (ensures (r) {condition})
           (ok s32 string n)))"
    )
}

#[test]
fn every_operator_is_accepted() {
    for condition in [
        "true",
        "flag",
        "(i32.lt_s n m)",
        "(and flag)",
        "(and flag (string=? s \"a\") (not flag))",
        "(or flag (i32.eq n 0))",
        "(==> flag (< n m))",
        "(== n m)",
        "(== s \"abc\")",
        "(== p (point 1 2))",
        "(== sh (circle 3))",
        "(== xs (list-new s32))",
        "(== o (some s32 n))",
        "(== r (ok s32 string n))",
        "(== flag true)",
        "(== real 1.5)",
        "(<= 0 n (list-len xs))",
        "(> 10 n -10)",
        "(>= n m)",
        "(forall (i 0 n) (< i n))",
        "(exists (i 0 (list-len xs)) (== (list-get xs i) n))",
        "(forall (x xs) (exists (y xs) (< x y)))",
        "(match r ((ok v) (== v n)) ((err why) (not (== why \"\"))))",
        "(match sh ((circle c) (< 0 c)) ((_) true))",
        "(let (total (+ n m)) (< total 100))",
        "(== (global.get $count) 0)",
        "(== (point.x p) (double n))",
        "(all-small xs 0)",
        "(even n)",
    ] {
        accept(&ensuring(condition));
    }
}

#[test]
fn integers_of_any_type_mix_and_arithmetic_is_unbounded() {
    for condition in [
        "(< n big word byte 5)",
        "(== byte big)",
        "(== (+ n big 1) (- (* word 2) byte))",
        "(== (- n) 3)",
        // an int is an index, and the other branch or arm of an integer one
        "(== (list-get xs (- (list-len xs) 1)) n)",
        "(== (string-ref s (+ n 1)) 0)",
        "(== (substring s 0 (- (string-len s) 1)) s)",
        "(== n (if flag (+ m 1) 0))",
        "(== n (if flag 0 (+ m 1)))",
        "(== n (match o ((some v) (+ v 1)) ((none) 0)))",
        // cast back, it can be passed to a function
        "(== (double (s32 (+ n 1))) m)",
        // between two s32 bounds the variable is an s32
        "(forall (i 0 n) (== (double i) i))",
        "(forall (i n big) (< i big))",
    ] {
        accept(&ensuring(condition));
    }
    refuse(
        &ensuring("(== (double (+ n 1)) m)"),
        &["argument type mismatch calling 'double': expected S32, got Int"],
    );
    refuse(
        &ensuring("(forall (i 0 (+ n 1)) (== (double i) i))"),
        &["expected S32, got Int"],
    );
    refuse(
        &ensuring("(== (f64 (+ n 1)) real)"),
        &["only to an integer type"],
    );
}

#[test]
fn ill_typed_conditions_are_refused() {
    for (condition, want) in [
        ("s", "'ensures' of function 'f' takes conditions"),
        ("(+ n 1)", "'ensures' of function 'f' takes conditions"),
        ("(and flag s)", "'and' takes conditions"),
        ("(not xs)", "'not' takes conditions"),
        ("(==> (+ n 1) flag)", "'==>' takes conditions"),
        ("(== n s)", "'==' compares two values of one type"),
        ("(== n real)", "got S32 and F64"),
        ("(== n flag)", "got S32 and Bool"),
        ("(< real 2.0)", "use the instructions, such as f64.lt"),
        ("(+ flag 1)", "'+' takes integers, got Bool"),
        ("(<= s s)", "'<=' takes integers, got Str"),
        (
            "(forall (i 0 real) true)",
            "bounds must be integers, got F64",
        ),
        ("(forall (x n) true)", "'forall' ranges over a list"),
        (
            "(exists (i 0 n) i-is-unbound)",
            "unknown variable 'i-is-unbound'",
        ),
        ("(exists (x xs) (+ x 1))", "'exists' takes a condition"),
        ("(and (exists (x xs) true) (< x 1))", "unknown variable 'x'"),
    ] {
        refuse(&ensuring(condition), &[want]);
    }
}

#[test]
fn malformed_clauses_are_refused() {
    for (condition, want) in [
        ("(and)", "'and' takes at least 1 condition, got 0"),
        ("(not flag flag)", "'not' takes 1 condition, got 2"),
        ("(==> flag)", "'==>' takes 2 conditions, got 1"),
        ("(== n n n)", "'==' takes 2 values, got 3"),
        ("(< n)", "'<' takes at least 2 integers, got 1"),
        ("(forall (i 0 n))", "(i low high)"),
        ("(forall ((i : s32)) true)", "(i low high)"),
        ("(forall (i : s32) true)", "(i low high)"),
        ("(exists i true)", "(i low high)"),
    ] {
        refuse(&ensuring(condition), &[want]);
    }
    let with = |clauses: &str| format!("(export (fn f ((n s32)) s32 {clauses} n))");
    accept(&with("(requires (< 0 n) (< n 9)) (ensures (r) (== r n))"));
    for (clauses, want) in [
        ("(requires)", "'requires' has no condition"),
        ("(ensures (r))", "'ensures' must name the result"),
        ("(ensures (== n 1))", "'ensures' must name the result"),
        ("(ensures r (== r 1))", "'ensures' must name the result"),
        (
            "(ensures (n) (== n 1))",
            "'n' names both the result and a parameter",
        ),
        (
            "(requires (== r n)) (ensures (r) true)",
            "unknown variable 'r'",
        ),
        (
            "(ensures (r) true) (requires true)",
            "malformed function definition",
        ),
        (
            "(requires true) (requires true)",
            "malformed function definition",
        ),
        ("(assures true)", "[(requires condition ...)]"),
    ] {
        refuse(&with(clauses), &[want]);
    }
}

#[test]
fn impure_conditions_are_refused() {
    for (condition, want) in [
        ("(== (global.set $count 1) 1)", "it sets global '$count'"),
        (
            "(== (bump n) n)",
            "it calls 'bump', which sets global '$count'",
        ),
        (
            "(forall (i 0 n) (== (sneaky i) i))",
            "it calls 'sneaky', which calls 'bump', which sets global '$count'",
        ),
        ("(== (ping n) n)", "it calls the import 'ping'"),
        ("(== (list-push! xs 1) 1)", "it changes a list in place"),
        ("(== (list-set! xs 0 1) 1)", "it changes a list in place"),
        (
            "(== (peek n) 1)",
            "it calls 'peek', which uses raw memory ('i32.load')",
        ),
        ("(== (i32.store n 1) 1)", "it uses raw memory ('i32.store')"),
        (
            "(== (memory.grow 1) 1)",
            "it uses raw memory ('memory.grow')",
        ),
        ("(== (string-addr s) 1)", "it uses raw memory"),
        ("(== (heap-alloc 8) 1)", "it uses raw memory"),
    ] {
        refuse(
            &ensuring(condition),
            &["'ensures' of function 'f' must have no effect", want],
        );
    }
}

#[test]
fn a_contract_only_looks_at_a_linear_value() {
    let program = |condition: &str| {
        format!(
            "(capability Store)
             (variant door (opened lin<s32>) (closed))
             (fn shut ((d door)) s32 (match d ((opened k) k) ((closed) 0)))
             (fn ready ((c borrow<Store>)) bool true)
             (export (fn g () s32 (with-cap (c Store) (h (& c)))))
             (fn h ((c borrow<Store>)) s32 1)
             (fn use-cap ((c Store)) s32 (requires (ready (& c))) (release-cap c))
             (export (fn f () s32 (use-door (opened 3))))
             (fn use-door ((d door)) s32 (requires {condition}) (shut d))"
        )
    };
    // Mentioned as often as you like, whatever the body does with it.
    accept(&program(
        "(or (match d ((opened k) (< 0 k)) ((closed) true)) (== d (closed)))",
    ));
    refuse(
        &program("(== (shut d) 0)"),
        &[
            "'requires' of function 'use-door'",
            "calls 'shut', which consumes its 'd'",
        ],
    );
    refuse(
        &program("(with-cap (c Store) (ready (& c)))"),
        &["mints the capability 'Store'"],
    );
}

#[test]
fn errors_point_into_the_contract() {
    let source =
        "(export (fn f ((n s32)) s32\n  (requires (< 0 n)\n            (== n \"a\"))\n  n))";
    refuse(source, &["prog.wisp:3:19", "(== n \"a\"))"]);
    let source = "(global $g s32 mut 0)\n(fn bump () s32 (global.set $g 1))\n\
                  (export (fn f ((n s32)) s32\n  (requires (and true\n     (== (bump) n)))\n  n))";
    refuse(source, &["prog.wisp:5:10", "calls 'bump'"]);
}

#[test]
fn operators_stay_out_of_code() {
    for body in [
        "(== n 1)",
        "(forall (i 0 n) true)",
        "(==> true true)",
        "(+ n 1)",
    ] {
        refuse(
            &format!("(export (fn f ((n s32)) s32 {body}))"),
            &["unknown function or operator"],
        );
    }
    // They are read again after a contract as they were before it.
    refuse(
        "(fn g ((n s32)) s32 (requires (== n 1)) n)
         (export (fn f ((n s32)) s32 (requires (== n 1)) (== n 1)))",
        &["unknown function or operator '=='"],
    );
}

/// Functions, macros and trait methods named like an operator keep their meaning in code,
/// and give way to it in a contract.
#[test]
fn operators_come_before_the_programs_own_names() {
    accept(
        "(fn and ((a s32) (b s32)) s32 (i32.and a b))
         (defmacro or (a b) `(if ,a 1 ,b))
         (define-syntax not (syntax-rules () ((_ a) (i32.eq a 0))))
         (export (fn f ((n s32)) s32
           (requires (and true true true) (or true true true) (not false))
           (and (or 0 1) n)))",
    );
    accept(
        "(include \"num.wisp\")
         (export (fn f ((n s64)) s64
           (requires (< 0 n 10) (= n n))
           (ensures (r) (== r (* n (+ n 1))))
           (* n (+ n 1))))",
    );
}

#[test]
fn macros_expand_inside_a_contract() {
    accept(
        "(defmacro in-range (i xs) `(and (<= 0 ,i) (< ,i (list-len ,xs))))
         (defmacro small (xs) `(forall (x ,xs) (< x 9)))
         (export (fn f ((x s32) (xs list<s32>)) s32
           (requires (in-range x xs) (small xs))
           (list-get xs x)))",
    );
    // A function a macro writes can have a contract too.
    accept(
        "(defmacro identity (name) `(+ ,name 0))
         (export (fn f ((n s32)) s32 (ensures (r) (== r (identity n))) n))",
    );
}

#[test]
fn a_generic_functions_contract_is_specialized() {
    let program = |condition: &str| {
        format!(
            "(include \"num.wisp\")
             (variant tree<T> (leaf) (node T))
             (record pair<T> (left T) (right T))
             (fn find<T> ((xs list<T>) (target T) (i s32)) option<s32>
               (where Eq<T>)
               (requires (<= 0 i (list-len xs)))
               (ensures (r) {condition})
               (if (i32.ge_s i (list-len xs)) (none s32)
                 (if (= (list-get xs i) target) (some s32 i)
                   (find xs target (i32.add i 1)))))
             (fn twice ((f fn<s32 -> s32>) (n s32)) s32
               (ensures (r) (== r (f (f n))))
               (f (f n)))
             (fn inc ((n s32)) s32 (i32.add n 1))
             (fn pick ((t tree<s32>) (p pair<s64>)) s64
               (requires (or (== t (leaf)) (match t ((node v) (< v 5)) ((_) false)))
                         (== (pair.left p) 3))
               (ensures (r) (== p (pair r 4)))
               (pair.left p))
             (export (fn f ((xs list<s32>) (ys list<f64>)) s32
               (let (a (find xs 3 0)) (let (b (find ys 2.0 0))
                 (let (c (pick (node 4) (pair 3s64 4s64))) (twice inc 1))))))"
        )
    };
    accept(&program(
        "(match r
           ((some k) (and (<= i k) (< k (list-len xs)) (== (list-get xs k) target)))
           ((none) (and (forall (k i (list-len xs)) (not (== (list-get xs k) target)))
                        (forall (x xs) (or true (= x target))))))",
    ));
    refuse(
        &program("(== r target)"),
        &["'==' compares two values of one type"],
    );
}

#[test]
fn a_literal_takes_the_type_it_is_compared_with() {
    accept(&ensuring("(== real 1)"));
    accept(&ensuring("(== word 1)"));
    accept(&ensuring("(== -1 byte)"));
}

/// The ticket rule of the design note (§5.2), without its `spec`s and lemma.
#[test]
fn the_design_notes_example_type_checks() {
    accept(
        r#"(variant status (open) (in-progress) (done) (closed))
           (variant action (set-status status) (assign string) (comment string))
           (record ticket (reporter string) (assignee option<string>) (status status))
           (record event (author string) (action action))
           (fn runs ((t ticket) (who string)) bool
             (if (string=? who (ticket.reporter t)) true
               (match (ticket.assignee t)
                 ((some k) (bool (string=? who k)))
                 ((none) false))))
           (fn allowed ((t ticket) (e event)) bool
             (match (event.action e)
               ((comment text) true)
               ((_) (runs t (event.author e)))))
           (fn after ((t ticket) (e event)) ticket
             (match (event.action e)
               ((set-status s) (ticket (ticket.reporter t) (ticket.assignee t) s))
               ((assign k) (ticket (ticket.reporter t) (some string k) (ticket.status t)))
               ((comment text) t)))
           (export (fn apply ((t ticket) (e event)) : result<ticket string>
             (ensures (r)
               (match r
                 ((ok n) (and (allowed t e) (== n (after t e))))
                 ((err why) (not (allowed t e)))))
             (if (allowed t e)
               (ok ticket string (after t e))
               (err ticket string "only its reporter and its assignee may do that"))))"#,
    );
}

/// Both back-ends run the function as if the contract weren't there, even one that is false:
/// checking it is the next step (plan item 6).
#[test]
fn a_contract_does_not_change_the_program() {
    let with = |contract: &str| {
        format!(
            "(export (fn g ((n s32)) s32 {contract} (i32.add n 1))) (export (fn f () s32 (g 1)))"
        )
    };
    let contract = "(requires (< n 0)) (ensures (r) (== r n))";
    let wasm = |source: &str| std::fs::read(compile(source).unwrap()).unwrap();
    assert_eq!(wasm(&with(contract)), wasm(&with("")));
    let value = eval_source_entry_with_host(&with(contract), Path::new("."), "f", &mut NullHost);
    assert_eq!(value.unwrap().to_string(), "2");
}

#[test]
fn a_contract_is_checked_at_the_repl() {
    let mut session = ReplSession::new();
    let mut feed = |form: &str| session.feed(form, &mut NullHost);
    feed(
        "(fn half ((n s32)) s32 (requires (<= 0 n)) (ensures (r) (<= (* 2 r) n)) (i32.div_s n 2))",
    )
    .unwrap();
    match feed("(half 9)").unwrap() {
        Outcome::Evaluated { value, .. } => assert_eq!(value.to_string(), "4"),
        other => panic!("{other:?}"),
    }
    let err = feed("(fn bad ((n s32)) s32 (requires (== n \"a\")) n)").unwrap_err();
    assert!(err.to_string().contains("'==' compares"), "{err}");
}
