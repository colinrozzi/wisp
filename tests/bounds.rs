// Every compiled indexed read checks its bounds (ticket t-c3c26e): `list-get`,
// `string-ref` and `substring` trap in `__granite_index_out_of_bounds` where `granite
// eval` reports an error, and the two back-ends accept exactly the same indices.

use granite::compiler::{self, Value};
use std::sync::atomic::{AtomicUsize, Ordering};
use wasmtime::{Config, Engine, Instance, Module, Store, Val};

static TEST_COUNTER: AtomicUsize = AtomicUsize::new(0);

const PRELUDE: &str = r#"
(record point (x s32) (y s32))
(fn ints () (list s32) (list-push (list-push (list-push (list-new s32) 10) 20) 30))
(fn wides () (list s64) (list-push (list-push (list-new s64) 10s64) 20s64))
(fn doubles () (list f64) (list-push (list-push (list-new f64) 1.0) 2.0))
(fn strings () (list string) (list-push (list-push (list-new string) "a") "bc"))
(fn points () (list point) (list-push (list-new point) (point 7 8)))
"#;

/// The s32 `expr` gives compiled, or its trap. Called directly, so that nothing but the
/// expression itself can fail.
fn compiled(expr: &str, rc: bool) -> Result<i32, String> {
    let id = TEST_COUNTER.fetch_add(1, Ordering::SeqCst);
    let base = std::env::temp_dir().join(format!("test_bounds_{}_{id}", std::process::id()));
    let source = base.with_extension("wisp");
    std::fs::write(
        &source,
        format!("{PRELUDE}(export (fn test-func () s32 {expr}))"),
    )
    .unwrap();
    let emit = compiler::EmitOptions {
        rc,
        debug_heap: true,
        ..Default::default()
    };
    let wasm = compiler::compile(&source, &base, emit)
        .unwrap_or_else(|e| panic!("{expr}: {e:?}"))
        .wasm;
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::new(&engine, std::fs::read(&wasm).unwrap()).unwrap();
    let _ = std::fs::remove_file(&source);
    let _ = std::fs::remove_file(&wasm);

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
        .map_err(|e| format!("{e:?}"))?;
    let word = |at: i32| {
        let mut b = [0u8; 4];
        memory.read(&store, at as usize, &mut b).unwrap();
        i32::from_le_bytes(b)
    };
    Ok(word(word(slots) + 24))
}

fn evaluated(expr: &str) -> Result<i32, String> {
    match compiler::eval_source(&format!("{PRELUDE}(fn test-func () s32 {expr})")) {
        Ok(Value::Int(n)) => Ok(n as i32),
        Ok(other) => panic!("{expr}: {other:?}"),
        Err(e) => Err(format!("{e:?}")),
    }
}

/// Both back-ends give `want`; None: eval reports an error and compiled code traps in
/// the bounds check, not in whatever the read happened to hit.
fn check(expr: &str, want: Option<i32>) {
    match (evaluated(expr), want) {
        (Ok(n), Some(want)) => assert_eq!(n, want, "eval {expr}"),
        (Err(e), None) => assert!(e.contains("out of"), "eval {expr}: {e}"),
        (got, _) => panic!("eval {expr}: {got:?}, want {want:?}"),
    }
    for rc in [true, false] {
        match (compiled(expr, rc), want) {
            (Ok(n), Some(want)) => assert_eq!(n, want, "compiled {expr}, rc {rc}"),
            (Err(e), None) => assert!(
                e.contains("__granite_index_out_of_bounds"),
                "compiled {expr}, rc {rc}: {e}"
            ),
            (got, _) => panic!("compiled {expr}, rc {rc}: {got:?}, want {want:?}"),
        }
    }
}

#[test]
fn list_get_checks_its_index() {
    check("(list-get (ints) 0)", Some(10));
    check("(list-get (ints) 2)", Some(30));
    check("(list-get (ints) 3)", None);
    check("(list-get (ints) -1)", None);
    check("(list-get (ints) 2147483647)", None);
    check("(list-get (ints) -2147483648)", None);
    // 4 * 2^30 wraps to 0, the first element's address.
    check("(list-get (ints) 1073741824)", None);
}

#[test]
fn list_get_checks_an_empty_list() {
    check("(list-get (list-new s32) 0)", None);
    check("(list-get (list-new s32) -1)", None);
    check("(string-len (list-get (list-new string) 0))", None);
}

/// Each element type loads its own way; a list held by a variable is borrowed, one made
/// in place is owned.
#[test]
fn list_get_checks_every_element_type() {
    check("(s32 (list-get (wides) 1))", Some(20));
    check("(s32 (list-get (wides) 2))", None);
    check("(s32 (list-get (doubles) 1))", Some(2));
    check("(s32 (list-get (doubles) -1))", None);
    check("(string-len (list-get (strings) 1))", Some(2));
    check("(string-len (list-get (strings) 2))", None);
    check("(point.y (list-get (points) 0))", Some(8));
    check("(point.y (list-get (points) 1))", None);
    check("(let (xs (strings)) (string-len (list-get xs 1)))", Some(2));
    check("(let (xs (strings)) (string-len (list-get xs -1)))", None);
}

#[test]
fn string_ref_checks_its_index() {
    check("(string-ref \"abc\" 0)", Some(97));
    check("(string-ref \"abc\" 2)", Some(99));
    check("(string-ref \"abc\" 3)", None);
    check("(string-ref \"abc\" -1)", None);
    // -4 is the string's own length word.
    check("(string-ref \"abc\" -4)", None);
    check("(string-ref \"abc\" 2147483647)", None);
    check("(string-ref \"\" 0)", None);
    check("(string-ref \"\" -1)", None);
    check("(string-ref (string-append \"a\" \"b\") 1)", Some(98));
    check("(string-ref (string-append \"a\" \"b\") 2)", None);
}

#[test]
fn substring_checks_its_bounds() {
    let len = |s: &str, from: i32, to: i32, want| {
        check(
            &format!("(string-len (substring \"{s}\" {from} {to}))"),
            want,
        );
        check(
            &format!("(string-len (substring (string-append \"{s}\" \"\") {from} {to}))"),
            want,
        );
    };
    len("abc", 0, 3, Some(3));
    len("abc", 1, 2, Some(1));
    len("abc", 3, 3, Some(0));
    len("", 0, 0, Some(0));
    // Past the end, before the start, and backwards.
    len("ab", 0, 12, None);
    len("abc", 4, 4, None);
    len("abc", -1, 2, None);
    len("abc", 0, -1, None);
    len("abc", -2, -1, None);
    len("abc", 2, 1, None);
    len("abc", -2147483648, 2147483647, None);
    len("", 0, 1, None);
    len("", -1, 0, None);
}
