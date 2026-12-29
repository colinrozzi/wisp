// A pattern inside a pattern, in Granite's `match` (t-b58e16). Wisp has them too, meaning
// the same: tests/interpreter.rs, test_interpreter_match_nested_patterns. Each program runs
// in both back-ends, and compiled with reference counting on (the debug heap's verifier
// checks every count as the export returns) and off.

use granite::compiler::{self, EmitOptions, Value};
use std::path::Path;
use std::sync::atomic::{AtomicUsize, Ordering};
use wasmtime::{Config, Engine, Instance, Module, Store, Val};

static TEST_COUNTER: AtomicUsize = AtomicUsize::new(0);

fn try_compile(source: &str, rc: bool) -> anyhow::Result<Vec<u8>> {
    let id = TEST_COUNTER.fetch_add(1, Ordering::SeqCst);
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join(format!(
        "target/nested-patterns/{}-{id}",
        std::process::id()
    ));
    std::fs::create_dir_all(&dir)?;
    let path = dir.join("prog.wisp");
    std::fs::write(&path, source)?;
    let emit = EmitOptions {
        rc,
        debug_heap: true,
        ..Default::default()
    };
    let wasm = compiler::compile(&path, &dir.join("prog"), emit).map(|a| a.wasm);
    let bytes = wasm.and_then(|w| Ok(std::fs::read(w)?));
    std::fs::remove_dir_all(&dir)?;
    bytes
}

fn compiled(source: &str, rc: bool) -> i64 {
    let wasm = try_compile(source, rc).unwrap_or_else(|e| panic!("{source}\n{e:#}"));
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::new(&engine, wasm).unwrap();
    let mut store = Store::new(&engine, ());
    let instance = Instance::new(&mut store, &module, &[]).unwrap();
    let memory = instance.get_memory(&mut store, "memory").unwrap();
    let alloc = instance
        .get_typed_func::<i32, i32>(&mut store, "__pack_alloc")
        .unwrap();
    let slots = alloc.call(&mut store, 8).unwrap();
    let f = instance.get_func(&mut store, "test-func").unwrap();
    let args = [0, 0, slots, slots + 4].map(Val::I32);
    f.call(&mut store, &args, &mut [Val::I32(0)])
        .unwrap_or_else(|e| panic!("rc {rc}\n{source}\n{e:?}"));
    let word = |at: i32| {
        let mut b = [0u8; 4];
        memory.read(&store, at as usize, &mut b).unwrap();
        i32::from_le_bytes(b)
    };
    word(word(slots) + 24).into()
}

/// The s32 `test-func` gives, in both back-ends.
fn run(source: &str) -> i64 {
    let eval = match compiler::eval_source(source) {
        Ok(Value::Int(n)) => n,
        other => panic!("{source}\n{other:?}"),
    };
    for rc in [true, false] {
        assert_eq!(compiled(source, rc), eval, "rc {rc}\n{source}");
    }
    eval
}

fn refused(source: &str, why: &str) {
    let compile = format!("{:#}", try_compile(source, true).expect_err(source));
    let eval = format!("{:#}", compiler::eval_source(source).expect_err(source));
    for error in [compile, eval] {
        assert!(error.contains(why), "{source}\nwanted: {why}\ngot: {error}");
    }
}

const TYPES: &str = "
(record point (x s32) (y s32))
(record named (id s64) (name string) (at point))
(variant shape (dot point) (pair point point) (blank))
";

/// TYPES and `(fn f ((v TY)) s32 BODY)`, called with each of `args`; the answers as the
/// digits of a number in base 100.
fn over(ty: &str, body: &str, args: &[&str]) -> String {
    let calls = args.iter().fold("0".to_string(), |sum, a| {
        format!("(i32.add (i32.mul {sum} 100) (f {a}))")
    });
    format!("{TYPES}(fn f ((v {ty})) s32 {body})\n(export (fn test-func () s32 {calls}))")
}

#[test]
fn a_part_can_be_a_pattern() {
    let ok_point = "(ok point string (point 3 4))";
    for (ty, body, args, want) in [
        // the ticket's
        (
            "shape",
            "(match v ((dot (point a b)) a) ((pair p q) 9) ((blank) 0))",
            &[
                "(dot (point 3 4))",
                "(pair (point 1 1) (point 1 1))",
                "(blank)",
            ][..],
            3_09_00,
        ),
        (
            "result<point string>",
            "(match v ((ok (point a b)) (i32.add a b)) ((err e) (string-len e)))",
            &[ok_point, "(err point string \"xx\")"],
            7_02,
        ),
        // two levels, and two patterns side by side
        (
            "result<option<point> s32>",
            "(match v ((ok (some (point a b))) (i32.sub b a)) ((ok (none)) 5) ((err n) n))",
            &[
                "(ok option<point> s32 (some point (point 3 4)))",
                "(ok option<point> s32 (none point))",
                "(err option<point> s32 8)",
            ],
            1_05_08,
        ),
        (
            "shape",
            "(match v ((pair (point a b) (point c d)) (i32.add (i32.mul a b) (i32.mul c d))) ((_) 1))",
            &["(pair (point 1 2) (point 3 4))", "(blank)"],
            14_01,
        ),
        // an arm that doesn't match inside passes on to the next, and a name takes anything
        (
            "result<result<s32 s32> s32>",
            "(match v ((ok (ok n)) n) ((ok other) (match other ((ok n) 0) ((err n) (i32.add n 1)))) ((err n) 7))",
            &[
                "(ok result<s32 s32> s32 (ok s32 s32 2))",
                "(ok result<s32 s32> s32 (err s32 s32 2))",
                "(err result<s32 s32> s32 2)",
            ],
            2_03_07,
        ),
        // the first arm that matches is taken, `_` only when no other does
        (
            "option<option<s32>>",
            "(match v ((_) 1) ((some (some n)) n) ((some n) 3) ((some (none)) 4))",
            &[
                "(some option<s32> (some s32 2))",
                "(some option<s32> (none s32))",
                "(none option<s32>)",
            ],
            2_03_01,
        ),
        // fields of different sizes, and a record in a record
        (
            "option<named>",
            "(match v ((some (named id name (point x y))) (i32.add (i32.wrap_i64 id) (i32.add (string-len name) (i32.mul x y)))) ((none) 0))",
            &["(some named (named 10s64 (string-append \"ab\" \"c\") (point 2 3)))"],
            19,
        ),
        // a record is taken apart as a one-case variant is
        (
            "point",
            "(match v ((point x y) (i32.sub x y)))",
            &["(point 9 4)"],
            5,
        ),
        (
            "named",
            "(match v ((named id name (point x y)) (i32.add (string-len name) y)))",
            &["(named 1s64 \"abc\" (point 2 3))"],
            6,
        ),
    ] {
        assert_eq!(run(&over(ty, body, args)), want, "{body}");
    }
}

/// The inner bindings of objects made as the program runs, kept, dropped, shared and given
/// back, by an owned value and a borrowed one: the debug heap checks every count.
#[test]
fn counts_stay_exact() {
    let source = |body: &str| {
        format!(
            r#"{TYPES}
(variant tree (leaf string) (node tree tree))
(fn text ((n s32)) string (string-append "abc" (if (i32.eq n 0) "" "d")))
(fn boxed ((n s32)) result<named string>
  (if (i32.eq n 0) (err named string (text 1)) (ok named string (named 1s64 (text n) (point n n)))))
(fn len ((r result<named string>)) s32
  (match r ((ok (named id name at)) (string-len name)) ((err e) 0)))
(fn name-of ((r result<named string>)) string
  (match r ((ok (named id name (point x y))) name) ((err e) e)))
(record holder (r option<result<named string>>) (note string))
(global $kept option<result<named string>> mut 0)
(fn held ((h holder)) s32
  (i32.add (match (holder.r h) ((some (ok (named id name at))) (i32.add (string-len name) (string-len (name-of (ok named string (named id name at)))))) ((_) 0))
    (string-len (holder.note h))))
(fn build ((d s32)) tree
  (if (i32.eq d 0) (leaf (text 0)) (node (build (i32.sub d 1)) (build (i32.sub d 1)))))
(fn rotate ((t tree)) tree
  (match t
    ((node (node a b) c) (node a (node b c)))
    ((node (leaf s) c) (node c (leaf s)))
    ((leaf s) (leaf s))))
(fn size ((t tree)) s32
  (match t ((leaf s) (string-len s)) ((node (leaf s) r) (i32.add (string-len s) (size r)))
    ((node l r) (i32.add (size l) (size r)))))
(export (fn test-func () s32 {body}))"#
        )
    };
    for (body, want) in [
        ("(i32.add (len (boxed 0)) (len (boxed 2)))", 4),
        ("(string-len (name-of (boxed 1)))", 4),
        // used again after the match, and shared with a binding that outlives it
        (
            "(let (r (boxed 1)) (i32.add (len r) (string-len (name-of r))))",
            8,
        ),
        (
            "(let (r (boxed 1)) (let (n (name-of r)) (i32.add (string-len n) (len r))))",
            8,
        ),
        // a value read out of another, from a parameter, and from a global
        (
            "(held (holder (some result<named string> (boxed 1)) (text 0)))",
            11,
        ),
        (
            "(begin (global.set $kept (some result<named string> (boxed 1))) (i32.add (match (global.get $kept) ((some (ok (named id name at))) (begin (global.set $kept (none result<named string>)) (string-len name))) ((_) 0)) (match (global.get $kept) ((some (ok n)) 100) ((_) 1))))",
            5,
        ),
        // an outer binding used by one arm only
        (
            "(let (s (text 1)) (match (boxed 1) ((ok (named i n (point x y))) (string-len n)) ((err e) (string-len s))))",
            4,
        ),
        // a nested binding with the name of an outer one
        (
            "(let (name (text 0)) (i32.add (match (boxed 1) ((ok (named i name at)) (string-len name)) ((err e) 0)) (string-len name)))",
            7,
        ),
        // `_` with an owned value
        (
            "(match (some result<named string> (boxed 1)) ((some (err e)) 1) ((_) 6))",
            6,
        ),
        ("(size (rotate (rotate (rotate (build 4)))))", 48),
        (
            "(let (t (build 3)) (i32.add (size (rotate t)) (size t)))",
            48,
        ),
    ] {
        assert_eq!(run(&source(body)), want, "{body}");
    }
}

/// An arm's body is in tail position: a loop through a nested pattern takes constant stack.
#[test]
fn a_loop_through_a_nested_pattern_is_a_loop() {
    let source = "
(variant step (go option<s32>) (stop))
(fn run ((s step) (sum s32)) s32
  (match s
    ((go (some n)) (run (if (i32.eq n 0) (stop) (go (some s32 (i32.sub n 1)))) (i32.add sum 1)))
    ((go (none)) sum)
    ((stop) sum)))
(export (fn test-func () s32 (run (go (some s32 300000)) 0)))";
    for rc in [true, false] {
        assert_eq!(compiled(source, rc), 300001);
    }
}

#[test]
fn generic_types_nest() {
    let source = "
(variant maybe<T> (just T) (nothing))
(record both<A B> (fst A) (snd B))
(variant tree<T> (leaf T) (node tree<T> tree<T>))
(trait Size<T> (fn size-of ((x T)) : s32))
(instance Size<s32> (fn size-of ((x s32)) : s32 x))
(instance Size<string> (fn size-of ((x string)) : s32 (string-len x)))
(fn wrap ((n s32)) maybe<both<s32 string>> (just (both n \"abc\")))
(fn open ((m maybe<both<s32 string>>)) s32
  (match m ((just (both n s)) (i32.add (size-of n) (size-of s))) ((nothing) 0)))
(fn deep ((m maybe<option<s32>>)) s32
  (match m ((just (some n)) (size-of n)) ((just (none)) 1) ((nothing) 2)))
(fn just-5 () maybe<option<s32>> (just (some s32 5)))
(fn left ((t tree<s32>) (d s32)) s32
  (match t ((node (leaf x) r) x) ((node l r) (left l d)) ((leaf x) d)))
(fn lf ((n s32)) tree<s32> (leaf n))
(fn nd ((l tree<s32>) (r tree<s32>)) tree<s32> (node l r))
(fn grow () tree<s32> (nd (nd (lf 30) (lf 1)) (lf 2)))
(export (fn test-func () s32 (i32.add (deep (just-5)) (i32.add (open (wrap 4)) (left (grow) 0)))))";
    assert_eq!(run(source), 42);
}

#[test]
fn macros_keep_their_names_apart() {
    let source = "
(record point (x s32) (y s32))
(define-syntax first-of (syntax-rules () ((_ e body)
  (match e ((ok (point tmp y)) (i32.add tmp body)) ((err x) 0)))))
(export (fn test-func () s32
  (let (tmp 40) (first-of (ok point string (point 2 0)) tmp))))";
    assert_eq!(run(source), 42);
}

#[test]
fn contracts_see_through_nested_patterns() {
    let source = "
(record point (x s32) (y s32))
(fn f ((r result<point s32>)) s32
  (requires (match r ((ok (point x y)) (< (+ x y) 10)) ((err e) (bool 1))))
  (match r ((ok (point x y)) (i32.add x y)) ((err e) e)))
(export (fn test-func () s32 (f (ok point s32 (point 4 5)))))";
    assert_eq!(run(source), 9);
    let broken = source.replace("4 5", "2147483647 5");
    let error = compiler::eval_source(&broken).unwrap_err().to_string();
    assert!(error.contains("contract failed"), "{error}");
}

#[test]
fn every_value_must_be_matched() {
    for (ty, body, missing) in [
        (
            "result<option<s32> s32>",
            "(match v ((ok (some n)) n) ((err e) e))",
            "(ok (none))",
        ),
        (
            "result<option<s32> s32>",
            "(match v ((ok (some n)) n) ((ok (none)) 1))",
            "(err _)",
        ),
        (
            "shape",
            "(match v ((dot (point a b)) a) ((pair p q) 1))",
            "(blank)",
        ),
        // each part is covered on its own, but not together
        (
            "both",
            "(match v ((both (some a) (none)) a) ((both (none) (some b)) b) ((both (none) (none)) 0))",
            "(both (some _) (some _))",
        ),
        (
            "both",
            "(match v ((both (some a) b) a) ((both a (some b)) b))",
            "(both (none) (none))",
        ),
    ] {
        let source = over(ty, body, &[]) + "(record both (fst option<s32>) (snd option<s32>))";
        refused(&source, &format!("non-exhaustive match: missing {missing}"));
    }
    let source = over(
        "both",
        "(match v ((both (some a) b) a) ((both a (some b)) b) ((both (none) c) 6))",
        &["(both (none s32) (none s32))"],
    ) + "(record both (fst option<s32>) (snd option<s32>))";
    assert_eq!(run(&source), 6);
}

#[test]
fn a_pattern_that_cannot_match_is_named() {
    for (ty, body, why) in [
        (
            "result<point string>",
            "(match v ((ok (circle r)) 1) ((err e) 2))",
            "record 'point' is not matched by the pattern (circle r)",
        ),
        (
            "option<shape>",
            "(match v ((some (circle r)) 1) ((_) 2))",
            "variant 'shape' has no case 'circle': (circle r)",
        ),
        (
            "option<option<s32>>",
            "(match v ((some (ok r)) 1) ((_) 2))",
            "option has no case 'ok': (ok r)",
        ),
        (
            "result<point string>",
            "(match v ((ok (point a)) 1) ((err e) 2))",
            "pattern 'point' expects 2 parts but 1 were provided: (point a)",
        ),
        (
            "result<s32 string>",
            "(match v ((ok (point a b)) 1) ((err e) 2))",
            "the pattern (point a b) can't match a value of type S32",
        ),
        (
            "result<point string>",
            "(match v ((ok (point a a)) 1) ((err e) 2))",
            "duplicate binding 'a' in match: (ok (point a a))",
        ),
        (
            "result<s32 string>",
            "(match v ((ok 7) 1) ((err e) 2))",
            "match expects a name or a pattern",
        ),
        (
            "result<option<s32> string>",
            "(match v ((ok (some \"x\")) 1) ((err e) 2))",
            "match expects a name or a pattern",
        ),
        (
            "result<s32 string>",
            "(match v ((ok ()) 1) ((err e) 2))",
            "match pattern cannot be empty",
        ),
    ] {
        refused(&over(ty, body, &[]), why);
    }
}

/// A linear value found inside a nested pattern has to be used, once, and `_` can't drop
/// one.
#[test]
fn linear_values_stay_linear_inside() {
    let program = |body: &str| {
        format!(
            "(variant conn (open lin<s32>) (closed))
(record tagged (id s32) (c conn))
(fn close ((h lin<s32>)) s32 h)
(fn f ((r result<tagged s32>)) s32 {body})
(export (fn test-func () s32 (f (ok tagged s32 (tagged 1 (open 7))))))"
        )
    };
    let rest = "((ok (tagged i (closed))) i) ((err e) e)";
    assert_eq!(
        run(&program(&format!(
            "(match r ((ok (tagged i (open h))) (i32.add i (close h))) {rest})"
        ))),
        8
    );
    // what `_` covers holds nothing linear, though its type could
    assert_eq!(
        run(&program(
            "(match r ((ok (tagged i (open h))) (close h)) ((_) 0))"
        )),
        7
    );
    refused(
        &program(&format!("(match r ((ok (tagged i (open h))) i) {rest})")),
        "match binding 'h' is linear and must be used exactly once (used 0 time(s))",
    );
    refused(
        &program(&format!(
            "(match r ((ok (tagged i (open h))) (i32.add (close h) (close h))) {rest})"
        )),
        "match binding 'h' is linear and must be used exactly once (used 2 time(s))",
    );
    // the part that holds it is as linear as it is
    refused(
        &program("(match r ((ok (tagged i c)) i) ((err e) e))"),
        "match binding 'c' is linear",
    );
    refused(
        &program("(match r ((ok (tagged i (closed))) i) ((_) 0))"),
        "'_' covers (ok (tagged _ (open _))), which holds a linear value",
    );
}

/// `_` takes anything and binds nothing, in a flat pattern too, so a pattern can have
/// several (in Wisp: tests/interpreter.rs, test_interpreter_match_wildcards).
#[test]
fn an_underscore_binds_nothing() {
    let pair = "(pair (point 1 2) (point 3 4))";
    for (ty, body, args, want) in [
        ("point", "(match v ((point _ _) 1))", "(point 1 2)", 1),
        ("point", "(match v ((point _ y) y))", "(point 1 2)", 2),
        ("shape", "(match v ((pair _ _) 1) ((_) 0))", pair, 1),
        (
            "shape",
            "(match v ((pair (point _ b) (point c _)) (i32.add (i32.mul b 10) c)) ((_) 0))",
            pair,
            23,
        ),
        // a `_` from outside is still that one
        (
            "shape",
            "(let (_ 5) (match v ((pair _ (point _ _)) _) ((_) 0)))",
            pair,
            5,
        ),
        // a counted value it takes is let go
        (
            "option<named>",
            "(match v ((some (named _ _ (point x _))) x) ((none) 0))",
            "(some named (named 1s64 (string-append \"a\" \"b\") (point 8 9)))",
            8,
        ),
    ] {
        assert_eq!(run(&over(ty, body, &[args])), want, "{body}");
    }
    refused(
        &over("option<s32>", "(match v ((some _) _) ((none) 0))", &[]),
        "_",
    );
    // it can't drop a linear value
    for pattern in ["(tagged i _)", "(tagged i (open _))"] {
        let source = format!(
            "(variant conn (open lin<s32>) (closed))
(record tagged (id s32) (c conn))
(fn f ((v tagged)) s32 (match v ({pattern} i) ((tagged i (closed)) 0)))
(export (fn test-func () s32 0))"
        );
        refused(&source, "match binding '_' is linear");
    }
    let flat = "(variant conn (open lin<s32>) (closed))
(fn f ((c conn)) s32 (match c ((open _) 1) ((closed) 0)))
(export (fn test-func () s32 0))";
    refused(flat, "match binding '_' is linear");
}
