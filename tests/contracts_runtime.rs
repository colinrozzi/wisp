// Contracts checked at run time, in both back-ends (docs/proposals/VERIFICATION.md §2.5):
// compiled code traps in a function named after the clause that failed, and `granite eval`
// reports the same words as an error.

use granite::compiler::{
    self, Contracts, EmitOptions, EvalOptions, Host, NullHost, Outcome, ReplSession, Value,
};
use std::path::Path;
use std::sync::atomic::{AtomicUsize, Ordering};
use wasmtime::{Caller, Config, Engine, Linker, Module, Store, Val, WasmBacktrace};

static TEST_COUNTER: AtomicUsize = AtomicUsize::new(0);

/// The s32 `test-func` gives compiled, or the name of the function it trapped in.
fn compiled(source: &str, contracts: Contracts, rc: bool) -> Result<i64, String> {
    let id = TEST_COUNTER.fetch_add(1, Ordering::SeqCst);
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join(format!(
        "target/contracts-runtime/{}-{id}",
        std::process::id()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("prog.wisp");
    std::fs::write(&path, source).unwrap();
    let emit = EmitOptions {
        contracts,
        rc,
        debug_heap: true,
        ..Default::default()
    };
    let wasm = compiler::compile(&path, &dir.join("prog"), emit)
        .unwrap_or_else(|e| panic!("{source}\n{e:#}"))
        .wasm;
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::from_file(&engine, &wasm).unwrap();
    std::fs::remove_dir_all(&dir).unwrap();

    let mut store = Store::new(&engine, ());
    let mut linker = Linker::new(&engine);
    linker
        .func_wrap(
            "host",
            "nop",
            |mut caller: Caller<'_, ()>, _: i32, _: i32, out: i32, out_len: i32| {
                let memory = caller.get_export("memory").unwrap().into_memory().unwrap();
                for slot in [out, out_len] {
                    memory.write(&mut caller, slot as usize, &[0; 4]).unwrap();
                }
                0
            },
        )
        .unwrap();
    let instance = linker.instantiate(&mut store, &module).unwrap();
    let memory = instance.get_memory(&mut store, "memory").unwrap();
    let alloc = instance
        .get_typed_func::<i32, i32>(&mut store, "__pack_alloc")
        .unwrap();
    let slots = alloc.call(&mut store, 8).unwrap();
    let f = instance.get_func(&mut store, "test-func").unwrap();
    let args = [0, 0, slots, slots + 4].map(Val::I32);
    f.call(&mut store, &args, &mut [Val::I32(0)]).map_err(|e| {
        let trace = e.downcast_ref::<WasmBacktrace>();
        let name = trace.and_then(|t| t.frames().first()?.func_name());
        let name = name.map_or_else(|| format!("{e:?}"), str::to_string);
        // pack, and so Theater, passes on this much of a trap.
        assert!(e.to_string().contains(&name), "{e}");
        name
    })?;
    let word = |at: i32| {
        let mut b = [0u8; 4];
        memory.read(&store, at as usize, &mut b).unwrap();
        i32::from_le_bytes(b)
    };
    let result = word(word(slots) + 24);
    if rc
        && let Ok(verify) = instance.get_typed_func::<(), i32>(&mut store, "__granite_heap_verify")
    {
        verify
            .call(&mut store, ())
            .unwrap_or_else(|e| panic!("{source}\nleaked or miscounted: {e:?}"));
    }
    Ok(result.into())
}

/// Answers `nop`, the one import a test here calls.
struct Nop;

impl Host for Nop {
    fn call(&mut self, _: &str, _: &str, _: &[Value]) -> anyhow::Result<Value> {
        Ok(Value::Unit)
    }
}

fn evaluated(source: &str, contracts: Contracts) -> Result<i64, String> {
    let options = EvalOptions {
        file: "prog.wisp".to_string(),
        contracts,
    };
    let source = source.to_string();
    std::thread::Builder::new()
        .stack_size(1 << 30)
        .spawn(move || {
            let dir = Path::new(".");
            compiler::eval_source_with_options(&source, dir, "test-func", &options, &mut Nop)
        })
        .unwrap()
        .join()
        .unwrap()
        .map(|v| match v {
            Value::Int(n) => n,
            other => panic!("{other:?}"),
        })
        .map_err(|e| format!("{e:#}"))
}

/// What both back-ends give, which must be the same.
fn run(source: &str, contracts: Contracts) -> Result<i64, String> {
    run_with(source, contracts, &[true, false])
}

fn run_with(source: &str, contracts: Contracts, rcs: &[bool]) -> Result<i64, String> {
    let eval = evaluated(source, contracts);
    for &rc in rcs {
        assert_eq!(compiled(source, contracts, rc), eval, "rc {rc}\n{source}");
    }
    eval
}

fn failure(clause: &str, function: &str, place: &str) -> Result<i64, String> {
    Err(format!(
        "contract failed: {clause} of '{function}', at {place}"
    ))
}

/// A function that requires (or ensures) `n` be positive, called with `n`.
fn positive(clause: &str, n: i32) -> String {
    format!(
        "(fn f ((n s32)) s32\n  {clause}\n  (i32.mul n 2))\n(export (fn test-func () s32 (f {n})))"
    )
}

#[test]
fn a_failed_requires_names_the_clause_and_its_place() {
    let clause = "(requires (< n 100) (> n 0))";
    assert_eq!(run(&positive(clause, 5), Contracts::Requires), Ok(10));
    assert_eq!(
        run(&positive(clause, -5), Contracts::Requires),
        failure("requires (> n 0)", "f", "prog.wisp:2:23")
    );
    assert_eq!(
        run(&positive(clause, 500), Contracts::Requires),
        failure("requires (< n 100)", "f", "prog.wisp:2:13")
    );
}

#[test]
fn the_switch() {
    let requires = positive("(requires (> n 0))", -5);
    let ensures = positive("(ensures (r) (== r (+ n 1)))", 5);
    assert_eq!(run(&requires, Contracts::Off), Ok(-10));
    assert_eq!(run(&ensures, Contracts::Off), Ok(10));
    assert_eq!(run(&ensures, Contracts::Requires), Ok(10));
    assert!(run(&requires, Contracts::All).is_err());
    assert_eq!(
        run(&ensures, Contracts::All),
        failure("ensures (== r (+ n 1))", "f", "prog.wisp:2:16")
    );
    // requires on, ensures off
    assert_eq!(Contracts::default(), Contracts::Requires);
    assert_eq!(EmitOptions::default().contracts, Contracts::Requires);
}

/// Off means off: the same wasm as with no contract at all.
#[test]
fn unchecked_contracts_cost_nothing() {
    let wasm = |clause: &str| {
        let id = TEST_COUNTER.fetch_add(1, Ordering::SeqCst);
        let root = Path::new(env!("CARGO_MANIFEST_DIR"));
        let dir = root.join(format!(
            "target/contracts-runtime/{}-{id}",
            std::process::id()
        ));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("prog.wisp"), positive(clause, 1)).unwrap();
        let emit = EmitOptions {
            contracts: Contracts::Off,
            ..Default::default()
        };
        let out = compiler::compile(&dir.join("prog.wisp"), &dir.join("prog"), emit).unwrap();
        let bytes = std::fs::read(out.wasm).unwrap();
        std::fs::remove_dir_all(&dir).unwrap();
        bytes
    };
    assert_eq!(wasm("(requires (> n 0)) (ensures (r) (== r n))"), wasm(""));
}

const DEFS: &str = r#"
(record point (x s32) (y s32))
(record named (name string) (at point))
(variant shape (dot) (circle s32) (box s32 s32))
(variant tree (leaf) (node tree s32 tree))
(global $count s32 mut 7)
(fn ints ((n s32)) list<s32>
  (if (i32.eq n 0) (list-new s32) (list-push (ints (i32.sub n 1)) n)))
(fn double ((n s32)) s32 (i32.add n n))
"#;

/// Whether `condition` holds as a `requires`, over many parameters, in both back-ends.
fn holds(condition: &str) -> bool {
    let source = format!(
        "{DEFS}
(fn f ((n s32) (m s32) (big s64) (word u64) (half u32) (byte u8) (flag bool) (real f64)
       (single f32) (s string) (xs list<s32>) (p point) (q named) (sh shape) (t tree)
       (o option<s32>) (e result<s32 string>) (pair tuple<s32 string>)) s32
  (requires {condition})
  1)
(export (fn test-func () s32
  (f 3 -4 9223372036854775807s64 (u64 -1s64) (u32 -1) 200u8 true 1.5 0.5f32 \"abc\" (ints 4)
     (point 1 2) (named \"p\" (point 3 4)) (box 5 6) (node (leaf) 1 (node (leaf) 2 (leaf)))
     (some s32 9) (err s32 string \"no\") (tuple 1 \"one\"))))"
    );
    match run(&source, Contracts::Requires) {
        Ok(1) => true,
        Err(e) if e.starts_with("contract failed: requires") => false,
        other => panic!("{condition}: {other:?}"),
    }
}

#[test]
fn every_operator_means_what_it_says() {
    for (condition, want) in [
        ("true", true),
        ("(i32.lt_s n m)", false),
        ("(and flag (> n 0) (< m 0))", true),
        ("(and flag (> n 0) (> m 0))", false),
        ("(or false (> m 0) flag)", true),
        ("(or false (> m 0))", false),
        ("(not flag)", false),
        ("(==> flag (> m 0))", false),
        ("(==> (> m 0) false)", true),
        ("(== flag (> n 0))", true),
        ("(<= 0 n (list-len xs))", true),
        ("(<= 0 n 2)", false),
        ("(> 10 n m)", true),
        ("(>= n 3 4)", false),
        ("(== (- n) -3)", true),
        ("(== (- n m 1) 6)", true),
        ("(== (* n m) -12)", true),
        ("(== (if flag n (+ m 1)) 3)", true),
        ("(let (total (+ n m)) (== total -1))", true),
        ("(== (match o ((some v) (+ v 1)) ((none) 0)) 10)", true),
        ("(match sh ((box a b) (< a b)) ((_) false))", true),
        ("(== (global.get $count) 7)", true),
        ("(== (double (s32 (+ n 1))) 8)", true),
    ] {
        assert_eq!(holds(condition), want, "{condition}");
    }
}

/// The logic short-circuits, so a condition can guard the next.
#[test]
fn logic_short_circuits() {
    for (condition, want) in [
        ("(and (< n 2) (== (list-get xs 99) 0))", false),
        ("(or (== n 3) (== (list-get xs 99) 0))", true),
        ("(==> (< n 2) (== (list-get xs 99) 0))", true),
    ] {
        assert_eq!(holds(condition), want, "{condition}");
    }
}

#[test]
fn equality_is_structural() {
    for (condition, want) in [
        ("(== s \"abc\")", true),
        ("(== s \"abd\")", false),
        ("(== p (point 1 2))", true),
        ("(== p (point 1 3))", false),
        ("(== q (named \"p\" (point 3 4)))", true),
        ("(== q (named \"p\" (point 4 4)))", false),
        ("(== sh (box 5 6))", true),
        ("(== sh (box 5 7))", false),
        ("(== sh (circle 5))", false),
        ("(== sh (dot))", false),
        ("(== t (node (leaf) 1 (node (leaf) 2 (leaf))))", true),
        ("(== t (node (leaf) 1 (node (leaf) 3 (leaf))))", false),
        ("(== xs (ints 4))", true),
        ("(== xs (ints 3))", false),
        ("(== xs (list-push (ints 3) 5))", false),
        ("(== o (some s32 9))", true),
        ("(== o (none s32))", false),
        ("(== (none s32) (none s32))", true),
        ("(== e (err s32 string \"no\"))", true),
        ("(== e (ok s32 string 1))", false),
        ("(== pair (tuple 1 \"one\"))", true),
        ("(== pair (tuple 1 \"two\"))", false),
        ("(== (tuple (+ n 1)) (tuple (- 5 1)))", true),
        ("(== (tuple (+ n 1)) (tuple (- 5 2)))", false),
        ("(== real 1.5)", true),
        ("(== single 0.25f32)", false),
        // a value is the same as itself, NaN too
        ("(== (f64.div 0.0 0.0) (f64.div 0.0 0.0))", true),
        ("(== (f64.div 0.0 0.0) 0.0)", false),
    ] {
        assert_eq!(holds(condition), want, "{condition}");
    }
}

/// `big` is the largest s64, `word` the largest u64, `half` the largest u32.
#[test]
fn integers_are_unbounded() {
    for (condition, want) in [
        ("(< big (+ big 1))", true),
        ("(< (- (- big) 1) (- (- big) 0))", true),
        ("(< (- (- big) 2) (- (- big) 1) 0)", true),
        ("(< big word)", true),
        ("(< word big)", false),
        ("(== (u64 -1s64) word)", true),
        ("(> word (- word 1))", true),
        ("(< m word)", true),
        ("(== half 4294967295s64)", true),
        ("(== half -1)", false),
        ("(== byte 200)", true),
        ("(== word (+ big big 1))", true),
        ("(== word (+ big big))", false),
        ("(== (* big big) (* (- big) (- big)))", true),
        ("(== (* big big big) (* (- big) big (- big)))", true),
        ("(< (* big big (- big)) (* big big) (* word word))", true),
        // (2^64 - 1)^2 = 2^128 - 2^65 + 1
        ("(== (- (* word word) 1) (* word (+ word 1)) )", false),
        (
            "(== (* word word) (+ (- (* (+ word 1) (+ word 1)) (* 2 (+ word 1))) 1))",
            true,
        ),
        ("(== (- (+ word 1) word) 1)", true),
        // a cast wraps
        ("(== (s32 (+ word 6)) 5)", true),
        ("(== (u8 (+ byte 100)) 44)", true),
        ("(== (s64 (+ big 1)) (- (- big) 1))", true),
        ("(let (x (+ word 1)) (< word x))", true),
        ("(== (if flag (+ word 1) n) (+ word 1))", true),
        ("(== (if flag n (+ word 1)) 3)", true),
        // as an index
        ("(== (list-get xs (- (list-len xs) 1)) 4)", true),
        ("(== (list-get xs (- (+ word 2) word)) 3)", true),
        ("(== (string-ref s (- n 3)) 97)", true),
        ("(== (substring s (- n 2) (+ n 0)) \"bc\")", true),
    ] {
        assert_eq!(holds(condition), want, "{condition}");
    }
}

/// An index that isn't an s32 is out of range, not wrapped into it.
#[test]
fn a_huge_index_is_out_of_range() {
    for index in ["(+ big 1 big 2)", "4294967296s64", "(* 65536 65536)"] {
        let source = format!(
            "(fn f ((xs list<s32>) (big s64)) s32 (requires (== (list-get xs (+ {index} 0)) 1)) 1)
             (export (fn test-func () s32
               (f (list-push (list-new s32) 1) 9223372036854775807s64)))"
        );
        let eval = evaluated(&source, Contracts::Requires).unwrap_err();
        assert!(eval.contains("out of bounds"), "{eval}");
        let wasm = compiled(&source, Contracts::Requires, true).unwrap_err();
        assert_eq!(wasm, "__granite_index_out_of_bounds");
    }
}

#[test]
fn quantifiers() {
    for (condition, want) in [
        ("(forall (i 0 4) (== (list-get xs i) (+ i 1)))", true),
        ("(forall (i 0 4) (< (list-get xs i) 4))", false),
        ("(forall (i 4 0) false)", true),
        ("(exists (i 0 4) (== (list-get xs i) n))", true),
        ("(exists (i 0 2) (== (list-get xs i) n))", false),
        ("(exists (i 0 0) true)", false),
        ("(forall (x xs) (<= 1 x 4))", true),
        ("(forall (x xs) (< x 4))", false),
        ("(exists (x xs) (== x 4))", true),
        ("(exists (x xs) (== x 5))", false),
        ("(forall (x (ints 0)) false)", true),
        // nested, over the function's variables and each other's
        ("(forall (x xs) (exists (y xs) (== (+ x y) 5)))", true),
        (
            "(forall (x xs) (exists (y xs) (== (+ x y) (+ n 1))))",
            false,
        ),
        ("(forall (n 5 9) (forall (n xs) (< n 5)))", true),
        ("(let (k (+ word 1)) (forall (x xs) (< x k)))", true),
        // bounds of other types
        ("(forall (i (- word 2) (+ word 1)) (< big i))", true),
        ("(exists (i (- word 2) (+ word 1)) (== i word))", true),
        ("(exists (i m big) (== i 10))", true),
        ("(exists (i 190u8 byte) (== i 199))", true),
        ("(exists (i 190u8 byte) (== i 200))", false),
        ("(exists (i (u64 -3s64) word) (== i (- word 1)))", true),
        ("(exists (i (u32 -3) half) (== i (- half 1)))", true),
        ("(exists (i 2147483646 2147483647) (== i 2147483646))", true),
        ("(exists (i (- big 1) big) (== i (- big 1)))", true),
    ] {
        assert_eq!(holds(condition), want, "{condition}");
    }
}

/// Sums 0..n, by steps of a loop with a contract.
fn summing(clauses: &str, n: i32) -> String {
    format!(
        "(fn count ((i s32) (n s32) (sum s64)) s64
  {clauses}
  (if (i32.eq i n) sum
    (count (i32.add i 1) n (i64.add sum (i64.extend_i32_s i)))))
(export (fn test-func () s32 (i32.wrap_i64 (i64.div_s (count 0 {n} 0s64) 1000s64))))"
    )
}

/// A checked loop is still a loop: a million steps in constant stack, in both back-ends.
#[test]
fn a_million_step_checked_loop() {
    let source = summing(
        "(requires (<= 0 i n) (<= 0 sum 499999500000)) (ensures (r) (<= n r))",
        1_000_000,
    );
    assert_eq!(run(&source, Contracts::All), Ok(499999500));
    for contracts in [Contracts::Off, Contracts::Requires] {
        assert_eq!(compiled(&source, contracts, true), Ok(499999500));
    }
}

/// The invariant that says what the loop computes, which takes more than 64 bits to check.
#[test]
fn a_loop_with_a_wide_invariant() {
    let clauses = "(requires (<= 0 i n) (== (* 2 sum) (* i (- i 1))))
  (ensures (r) (== (* 2 r) (* n (- n 1))))";
    assert_eq!(run(&summing(clauses, 2000), Contracts::All), Ok(1999));
    // The outermost call's ensures is checked.
    assert_eq!(
        run(&summing("(ensures (r) (== r 0))", 2000), Contracts::All),
        failure("ensures (== r 0)", "count", "prog.wisp:2:16")
    );
}

/// A step's `requires` is checked however the loop is entered.
#[test]
fn every_step_checks_requires() {
    let source = "(fn down ((n s32)) s32
  (requires (> n 3))
  (ensures (r) (== r 0))
  (if (i32.eq n 0) 0 (down (i32.sub n 1))))
(export (fn test-func () s32 (down 1000)))";
    for contracts in [Contracts::Requires, Contracts::All] {
        assert_eq!(
            run(source, contracts),
            failure("requires (> n 3)", "down", "prog.wisp:2:13")
        );
    }
}

#[test]
fn a_million_step_mutual_loop() {
    let source = "(fn even ((n s32)) bool
               (requires (<= 0 n)) (ensures (r) (== r (== (i32.rem_s n 2) 0)))
               (if (i32.eq n 0) true (odd (i32.sub n 1))))
             (fn odd ((n s32)) bool
               (requires (<= 0 n)) (ensures (r) (== r (== (i32.rem_s n 2) 1)))
               (if (i32.eq n 0) false (even (i32.sub n 1))))
             (export (fn test-func () s32 (if (even 1000000) 1 0)))";
    assert_eq!(run(source, Contracts::All), Ok(1));
}

/// A checked loop that builds a list still pushes in place: 100k steps that copied it each
/// time would copy 20 GB.
#[test]
fn requires_does_not_make_a_push_copy() {
    let source = "(fn fill ((xs list<s32>) (n s32)) list<s32>
               (requires (<= (list-len xs) n))
               (if (i32.eq (list-len xs) n) xs (fill (list-push xs 1) n)))
             (export (fn test-func () s32 (list-len (fill (list-new s32) 100000))))";
    let start = std::time::Instant::now();
    assert_eq!(compiled(source, Contracts::Requires, true), Ok(100000));
    assert!(start.elapsed().as_secs() < 20, "{:?}", start.elapsed());
}

/// A contract may call the function it is on, or one that calls it. Checking those calls'
/// own contracts would never end.
#[test]
fn a_contract_that_reaches_its_own_function() {
    let source = |n: i32| {
        format!(
            "(fn clamp ((n s32)) s32
  (ensures (r) (== (clamp r) r) (<= 0 r 9))
  (if (i32.lt_s n 0) 0 (if (i32.gt_s n 9) 9 n)))
(fn size ((n s32)) s32
  (requires (valid n))
  (i32.add n 1))
(fn valid ((n s32)) bool (bool (i32.gt_s (size n) 1)))
(export (fn test-func () s32 (i32.add (clamp 50) (size {n}))))"
        )
    };
    for contracts in [Contracts::Requires, Contracts::All] {
        assert_eq!(run(&source(3), contracts), Ok(13));
        assert_eq!(
            run(&source(0), contracts),
            failure("requires (valid n)", "size", "prog.wisp:5:13")
        );
    }
}

/// An `ensures` sees the arguments as they were, and heap values survive both.
#[test]
fn ensures_sees_arguments_and_result() {
    let source = |step: i32| {
        format!(
            "(fn add ((xs list<string>) (s string)) list<string>
  (ensures (r) (== (list-len r) (+ (list-len xs) {step})) (exists (x r) (== x s))
               (forall (i 0 (list-len xs)) (== (list-get r i) (list-get xs i))))
  (list-push xs s))
(export (fn test-func () s32
  (list-len (add (add (list-new string) \"a\") (string-append \"b\" \"c\")))))"
        )
    };
    // Without reference counting, list-push changes the argument itself.
    let run = |source: &str| run_with(source, Contracts::All, &[true]);
    assert_eq!(run(&source(1)), Ok(2));
    assert_eq!(
        run(&source(2)),
        failure(
            "ensures (== (list-len r) (+ (list-len xs) 2))",
            "add",
            "prog.wisp:2:16"
        )
    );
}

#[test]
fn a_function_that_returns_unit() {
    let source = |want: i32| {
        format!(
            "(import host nop () unit) (global $g s32 mut 0)
(fn nothing () unit (ensures (r) (== (global.get $g) {want})) (nop))
(export (fn test-func () s32 (begin (nothing) 4)))"
        )
    };
    assert_eq!(run(&source(0), Contracts::All), Ok(4));
    assert_eq!(
        run(&source(1), Contracts::All),
        failure(
            "ensures (== (global.get $g) 1)",
            "nothing",
            "prog.wisp:2:34"
        )
    );
}

#[test]
fn linear_values_and_capabilities() {
    let source = "(capability Store)
             (variant door (opened lin<s32>) (closed))
             (fn ready ((c borrow<Store>)) bool true)
             (fn use-cap ((c Store)) s32
               (requires (ready (& c)) (== c c) (forall (i 0 2) (ready (& c))))
               (ensures (r) (== r 0))
               (release-cap c))
             (fn use-door ((d door)) s32
               (requires (match d ((opened k) (< 0 k)) ((closed) true)) (not (== d (closed))))
               (ensures (r) (== d (opened r)))
               (match d ((opened k) k) ((closed) 0)))
             (export (fn test-func () s32
               (i32.add (with-cap (c Store) (use-it (& c))) (use-door (opened 3)))))
             (fn use-it ((c borrow<Store>)) s32 1)";
    assert_eq!(run(source, Contracts::All), Ok(4));
}

/// Written by a macro, a condition is shown expanded, at the clause that uses it.
#[test]
fn a_condition_a_macro_writes() {
    let source = "(defmacro in-range (i xs) `(and (<= 0 ,i) (< ,i (list-len ,xs))))
(fn f ((k s32) (xs list<s32>)) s32
  (requires (in-range k xs))
  (list-get xs k))
(export (fn test-func () s32 (f 1 (list-push (list-new s32) 1))))";
    assert_eq!(
        run(source, Contracts::Requires),
        failure(
            "requires (and (<= 0 k) (< k (list-len xs)))",
            "f",
            "prog.wisp:3:3"
        )
    );
}

/// Over several lines, with a comment, quotes and a bracket in a string.
#[test]
fn a_condition_is_shown_on_one_line() {
    let source = "(fn f ((s string)) s32
  (requires (or (== s \"a)\\\"\") ; the usual
                (== s \"é\")))
  1)
(export (fn test-func () s32 (f \"b\")))";
    assert_eq!(
        run(source, Contracts::Requires),
        failure(
            "requires (or (== s \"a)\\\"\") (== s \"é\"))",
            "f",
            "prog.wisp:2:13"
        )
    );
}

#[test]
fn the_repl_checks_contracts() {
    let mut session = ReplSession::new();
    let mut feed = |form: &str| session.feed(form, &mut NullHost);
    feed("(fn half ((n lin<s32>)) s32 (requires (<= 0 n)) (i32.div_s n 2))").unwrap();
    match feed("(half 9)").unwrap() {
        Outcome::Evaluated { value, .. } => assert_eq!(value.to_string(), "4"),
        other => panic!("{other:?}"),
    }
    assert_eq!(
        feed("(half -9)").unwrap_err().to_string(),
        "contract failed: requires (<= 0 n) of 'half', at <repl>:1:39"
    );
}
