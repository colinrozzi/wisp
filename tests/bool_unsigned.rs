// bool, u8, u16, u32 and u64 in source: literals, arithmetic and comparison. Every
// program is compiled and run, and evaluated by the tree-walker; both must agree.

use granite::compiler::{self, EmitOptions, NullHost, Outcome, ReplSession, eval_source};
use pack::abi::Value;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use wasmtime::Module;

#[path = "support/cgrf_guest.rs"]
mod cgrf_guest;
use cgrf_guest::Guest;

static TEST_COUNTER: AtomicUsize = AtomicUsize::new(0);

/// Compile `source` where `(include "unsigned.wisp")` finds the standard library's.
fn compile(source: &str) -> Result<PathBuf, String> {
    let id = TEST_COUNTER.fetch_add(1, Ordering::SeqCst);
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join(format!("target/bool-unsigned/{}-{id}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    for lib in ["num.wisp", "unsigned.wisp"] {
        std::fs::copy(root.join("std").join(lib), dir.join(lib)).unwrap();
    }
    let src = dir.join("prog.wisp");
    std::fs::write(&src, source).unwrap();
    compiler::compile(&src, &dir.join("prog"), EmitOptions::default())
        .map(|c| c.wasm)
        .map_err(|e| format!("{e:#}"))
}

/// The value of `body`, a `ty`, after the definitions `defs`: compiled, and checked
/// against how the tree-walker prints it.
fn run_with(defs: &str, ty: &str, body: &str) -> Value {
    let source = format!("{defs}\n(export (fn test-func () {ty} {body}))");
    let wasm = compile(&source).unwrap_or_else(|e| panic!("{body}: {e}"));
    let mut guest = Guest::new(&Module::from_file(&cgrf_guest::engine(), wasm).unwrap());
    let compiled = guest.call("test-func", Value::Tuple(vec![]));

    let std = Path::new(env!("CARGO_MANIFEST_DIR")).join("std");
    let evaluated =
        compiler::eval_source_entry_with_host(&source, &std, "test-func", &mut NullHost)
            .unwrap_or_else(|e| panic!("{body}: {e:#}"));
    let printed = match &compiled {
        Value::Bool(b) => b.to_string(),
        Value::U8(n) => n.to_string(),
        Value::U16(n) => n.to_string(),
        Value::U32(n) => n.to_string(),
        Value::U64(n) => n.to_string(),
        Value::S32(n) => n.to_string(),
        Value::S64(n) => n.to_string(),
        Value::F64(n) => n.to_string(),
        other => panic!("{body}: unexpected result {other:?}"),
    };
    assert_eq!(evaluated.to_string(), printed, "eval of {body}");
    compiled
}

fn run(ty: &str, body: &str) -> Value {
    run_with("", ty, body)
}

/// The error for `body` at `ty`, the same from both back-ends.
fn error(ty: &str, body: &str) -> String {
    let source = format!("(export (fn test-func () {ty} {body}))");
    let evaluated = format!("{:#}", eval_source(&source).expect_err(body));
    compile(&source).expect_err(body);
    evaluated
}

#[test]
fn test_bool_literals() {
    assert_eq!(run("s32", "(if true 1 2)"), Value::S32(1));
    assert_eq!(run("s32", "(if false 1 2)"), Value::S32(2));
    assert_eq!(run("bool", "true"), Value::Bool(true));
    assert_eq!(run("bool", "(let (b : bool false) b)"), Value::Bool(false));
    // A binding of that name wins, as for any name.
    assert_eq!(run("s32", "(let (true 7) true)"), Value::S32(7));
}

#[test]
fn test_bool_from_comparison_and_logic() {
    assert_eq!(run("bool", "(bool (i32.lt_s 1 2))"), Value::Bool(true));
    assert_eq!(
        run("bool", "(bool (i64.gt_u 1u64 2u64))"),
        Value::Bool(false)
    );
    assert_eq!(
        run("bool", "(bool (i32.and true false))"),
        Value::Bool(false)
    );
    assert_eq!(run("bool", "(bool (i32.or true false))"), Value::Bool(true));
    assert_eq!(
        run("bool", "(bool (i32.xor true true))"),
        Value::Bool(false)
    );
    assert_eq!(run("s32", "(i32.eq true (bool 5))"), Value::S32(1));
    let e = error("bool", "(i32.lt_s 1 2)");
    assert!(e.contains("(bool ...)"), "{e}");
}

#[test]
fn test_unsigned_literals() {
    assert_eq!(run("u8", "255u8"), Value::U8(255));
    assert_eq!(run("u16", "65535u16"), Value::U16(65535));
    assert_eq!(run("u32", "4294967295u32"), Value::U32(u32::MAX));
    assert_eq!(run("u64", "18446744073709551615u64"), Value::U64(u64::MAX));
    // A plain literal takes the type it is used at.
    assert_eq!(run("u64", "5"), Value::U64(5));
    assert_eq!(
        run("u32", "(let (x : u32 4000000000) x)"),
        Value::U32(4_000_000_000)
    );
    assert_eq!(run("u64", "(i64.add 5u64 1)"), Value::U64(6));
    assert_eq!(run("u32", "(i32.mul 2 5u32)"), Value::U32(10));
}

#[test]
fn test_unsigned_literal_out_of_range() {
    for (ty, literal, max) in [
        ("u8", "256u8", "255"),
        ("u16", "65536u16", "65535"),
        ("u32", "4294967296u32", "4294967295"),
        ("u32", "-1u32", "4294967295"),
        ("u64", "18446744073709551616u64", "18446744073709551615"),
    ] {
        let e = error(ty, literal);
        let expected = format!("literal '{literal}' is out of range for {ty} (0 to {max})");
        assert!(e.contains(&expected), "{e}");
    }
}

#[test]
fn test_cast_literal_wraps_like_a_cast_value() {
    assert_eq!(run("u8", "(u8 300)"), Value::U8(44));
    assert_eq!(run("u8", "(let (x 300) (u8 x))"), Value::U8(44));
    assert_eq!(run("u32", "(u32 -1)"), Value::U32(u32::MAX));
    assert_eq!(run("u64", "(u64 -1)"), Value::U64(u64::MAX));
}

#[test]
fn test_u32_and_u64_instructions() {
    let max32 = "4294967295u32";
    let max64 = "18446744073709551615u64";
    for (body, want) in [
        ("(i32.add MAX 2u32)", 1),
        ("(i32.sub 0u32 1u32)", u32::MAX),
        ("(i32.mul MAX 2u32)", u32::MAX - 1),
        ("(i32.div_u MAX 2u32)", u32::MAX / 2),
        ("(i32.rem_u MAX 10u32)", 5),
        ("(i32.shr_u MAX 1u32)", u32::MAX >> 1),
        ("(i32.shr_u MAX 0u32)", u32::MAX),
        ("(i32.shl 1u32 33u32)", 2),
        ("(i32.rotl 2147483649u32 1u32)", 3),
        ("(i32.and MAX 7u32)", 7),
    ] {
        let body = body.replace("MAX", max32);
        assert_eq!(run("u32", &body), Value::U32(want), "{body}");
    }
    for (body, want) in [
        ("(i64.add (u64 1) (u64 2))", 3),
        ("(i64.sub 0u64 1u64)", u64::MAX),
        ("(i64.div_u MAX 2u64)", u64::MAX / 2),
        ("(i64.rem_u MAX 10u64)", 5),
        ("(i64.shr_u MAX 1u64)", u64::MAX >> 1),
        ("(i64.xor MAX 1u64)", u64::MAX - 1),
    ] {
        let body = body.replace("MAX", max64);
        assert_eq!(run("u64", &body), Value::U64(want), "{body}");
    }
    for (body, want) in [
        ("(i32.gt_u 4294967295u32 1u32)", 1),
        ("(i32.lt_u 4294967295u32 1u32)", 0),
        ("(i32.eq 5u32 5u32)", 1),
        ("(i64.ge_u 18446744073709551615u64 1u64)", 1),
        ("(i64.ne 5u64 5u64)", 0),
    ] {
        assert_eq!(run("s32", body), Value::S32(want), "{body}");
    }
}

#[test]
fn test_signed_instructions_are_unchanged() {
    assert_eq!(run("s32", "(i32.div_u -1 2)"), Value::S32(i32::MAX));
    assert_eq!(run("s32", "(i32.lt_u -1 1)"), Value::S32(0));
    assert_eq!(run("s32", "(i32.shr_u -1 0)"), Value::S32(-1));
    assert_eq!(run("s64", "(i64.rem_s -7 5s64)"), Value::S64(-2));
}

#[test]
fn test_signedness_is_not_mixed() {
    let e = error("s32", "(i32.lt_s 1u32 2u32)");
    assert!(e.contains("i32.lt_u"), "{e}");
    let e = error("u64", "(i64.add 1u64 (i64.const 2))");
    assert!(e.contains("expected U64, got S64"), "{e}");
    let e = error("u32", "(i32.add 1u32 (u16 2))");
    assert!(e.contains("expected U32, got U16"), "{e}");
}

#[test]
fn test_narrow_values_compute_at_s32() {
    assert_eq!(run("s32", "(i32.add 65535u16 1u16)"), Value::S32(65536));
    assert_eq!(run("u16", "(u16 (i32.add 65535u16 1u16))"), Value::U16(0));
    assert_eq!(run("s32", "(i32.lt_s 1u16 2u16)"), Value::S32(1));
}

#[test]
fn test_unsigned_casts() {
    let max32 = "4294967295u32";
    assert_eq!(
        run("u64", &format!("(u64 {max32})")),
        Value::U64(4294967295)
    );
    assert_eq!(
        run("s64", &format!("(s64 {max32})")),
        Value::S64(4294967295)
    );
    assert_eq!(run("s32", &format!("(s32 {max32})")), Value::S32(-1));
    assert_eq!(
        run("f64", &format!("(f64 {max32})")),
        Value::F64(4294967295.0)
    );
    assert_eq!(
        run("f64", "(f64 9223372036854775808u64)"),
        Value::F64(9223372036854775808.0)
    );
    assert_eq!(run("u32", "(u32 3000000000.5)"), Value::U32(3_000_000_000));
    assert_eq!(run("u8", "(u8 7.5)"), Value::U8(7));
    assert_eq!(run("bool", "(bool 0.5)"), Value::Bool(true));
    assert_eq!(run("s32", "(s32 true)"), Value::S32(1));
}

#[test]
fn test_unsigned_library_instances() {
    let num = r#"(include "num.wisp") (include "unsigned.wisp")"#;
    let max64 = "18446744073709551615u64";
    assert_eq!(run_with(num, "u8", "(+ 250u8 10u8)"), Value::U8(4));
    assert_eq!(run_with(num, "u16", "(- 0u16 1u16)"), Value::U16(65535));
    assert_eq!(run_with(num, "u16", "(* 256u16 256u16)"), Value::U16(0));
    assert_eq!(
        run_with(num, "u32", "(/ 4294967295u32 2u32)"),
        Value::U32(i32::MAX as u32)
    );
    assert_eq!(run_with(num, "u64", "(+ (u64 1) (u64 2))"), Value::U64(3));
    assert_eq!(run_with(num, "u64", "(+ (one) 1u64)"), Value::U64(2));
    assert_eq!(
        run_with(num, "s32", &format!("(> {max64} 1u64)")),
        Value::S32(1)
    );
    assert_eq!(
        run_with(num, "s32", "(< 4294967295u32 1u32)"),
        Value::S32(0)
    );
    assert_eq!(run_with(num, "s32", "(= true false)"), Value::S32(0));
    assert_eq!(
        run_with(num, "s32", "(= (i32.add 1u32 2u32) 3u32)"),
        Value::S32(1)
    );
}

#[test]
fn test_unsigned_globals_and_derived_eq() {
    let defs = r#"
(global $n u64 mut 18446744073709551615u64)
(global $on bool const true)
(record reading (at u64) (id u32) (port u16) (ok bool))
(trait (Eq T) (fn = ((a : T) (b : T)) : s32))
(derive Eq reading)
(fn same ((a reading) (b reading)) s32 (= a b))
"#;
    assert_eq!(
        run_with(defs, "u64", "(global.get $n)"),
        Value::U64(u64::MAX)
    );
    assert_eq!(
        run_with(defs, "bool", "(global.get $on)"),
        Value::Bool(true)
    );
    let reading = "(let (a (reading 1u64 2u32 3u16 true))
       (let (b (reading 1u64 2u32 3u16 OK)) (same a b)))";
    for (ok, want) in [("true", 1), ("false", 0)] {
        let body = reading.replace("OK", ok);
        assert_eq!(run_with(defs, "s32", &body), Value::S32(want));
    }
}

#[test]
fn test_repl_keeps_bound_types() {
    let mut session = ReplSession::new();
    let mut feed = |src: &str| match session.feed(src, &mut NullHost).unwrap() {
        Outcome::Defined(name) => name,
        Outcome::Bound { value, .. } | Outcome::Evaluated { value, .. } => value.to_string(),
    };
    assert_eq!(
        feed("(define big 18446744073709551615u64)"),
        "18446744073709551615"
    );
    assert_eq!(feed("(i64.div_u big 2u64)"), "9223372036854775807");
    assert_eq!(feed("(define small 4294967295u32)"), "4294967295");
    assert_eq!(feed("(i32.sub small 1u32)"), "4294967294");
    assert_eq!(feed("(define yes true)"), "true");
    assert_eq!(feed("(if yes 1 2)"), "1");
}
