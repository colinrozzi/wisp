//! Wisp compiler (dual back-end) — see docs/changes/WISP-COMPILER.md.
//!
//! B0: prove the target. A first-order Wisp function, compiled by specializing the
//! interpreter over the real `value` representation (tests/fixtures/
//! wisp-compiled-add1.wisp), builds to a Pack package and runs correctly. This also
//! pins that the interpreter's value runtime stays includable standalone.

use std::path::PathBuf;

use wasmtime::{Config, Engine, Instance, Module, Store};

/// Compile a fixture and call a nullary exported function returning s32, decoding the
/// Pack CGRF result (s32 payload at +24: 16-byte CGRF header + 8-byte node header).
/// Compile `source` to `out` on a 1 GiB stack, one compile at a time. A Granite compile of a
/// module with the Wisp runtime takes a few GB at its peak; one per test thread in parallel took
/// this test binary near 10 GB, and the kernel killed it (ticket 0327). The tests still run
/// in parallel; only their compiles take turns.
fn compile_big(source: &std::path::Path, out: &std::path::Path) -> PathBuf {
    static ONE_AT_A_TIME: std::sync::Mutex<()> = std::sync::Mutex::new(());
    let _turn = ONE_AT_A_TIME.lock().unwrap_or_else(|e| e.into_inner());
    std::thread::scope(|s| {
        std::thread::Builder::new()
            .stack_size(1 << 30)
            .spawn_scoped(s, || {
                granite::compile(source, out, granite::EmitOptions::default())
                    .expect("compile")
                    .wasm
            })
            .expect("spawn big-stack compile thread")
            .join()
            .expect("big-stack compile thread panicked")
    })
}

fn compile_and_call_i32(fixture: &str, func: &str) -> i32 {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let source = root.join(fixture);
    // one path per call: tests run in parallel, and a shared one let one test
    // read the wasm another was writing
    let out_base =
        std::env::temp_dir().join(format!("wisp_compiler_{}_{func}", std::process::id()));

    // The value runtime recurses per expression node; build on a large stack.
    let wasm_path = compile_big(&source, &out_base);
    let wasm = std::fs::read(&wasm_path).expect("read compiled wasm");

    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).expect("engine");
    let module = Module::new(&engine, &wasm).expect("module");
    let mut store = Store::new(&engine, ());
    let instance = Instance::new(&mut store, &module, &[]).expect("instantiate");
    let f = instance
        .get_func(&mut store, func)
        .unwrap_or_else(|| panic!("export {func} not found"));
    let memory = instance.get_memory(&mut store, "memory").expect("memory");

    let (in_ptr, in_len, out_ptr_ptr, out_len_ptr) = (0x1000, 0, 0x2000, 0x2004);
    let mut results = [wasmtime::Val::I32(0)];
    f.call(
        &mut store,
        &[
            wasmtime::Val::I32(in_ptr),
            wasmtime::Val::I32(in_len),
            wasmtime::Val::I32(out_ptr_ptr),
            wasmtime::Val::I32(out_len_ptr),
        ],
        &mut results,
    )
    .expect("call failed");

    let mut ptr_buf = [0u8; 4];
    memory
        .read(&store, out_ptr_ptr as usize, &mut ptr_buf)
        .expect("read out ptr");
    let out_ptr = i32::from_le_bytes(ptr_buf);
    let mut buf = [0u8; 4];
    memory
        .read(&store, (out_ptr + 24) as usize, &mut buf)
        .expect("read result");
    i32::from_le_bytes(buf)
}

#[test]
fn b0_first_order_compiled_function_over_value_runs() {
    // (lambda (x) (+ x 1)) applied to 41, specialized over the real `value` type,
    // compiled to a Pack package, unwrapped to s32 at the boundary.
    assert_eq!(
        compile_and_call_i32("tests/fixtures/wisp-compiled-add1.wisp", "demo-int"),
        42
    );
}

/// M1 (docs/changes/WISP-COMPILER.md): the runtime alone, the value type and the builtins,
/// compiles and runs with no reader and no evaluator. Compiled Wisp calls these functions
/// directly, so runtime.wisp must never come to depend on the evaluator again.
#[test]
fn the_runtime_compiles_and_runs_without_the_evaluator() {
    let fixture = "tests/fixtures/wisp-runtime-only.wisp";
    assert_eq!(compile_and_call_i32(fixture, "runtime-strings"), 5);
    assert_eq!(compile_and_call_i32(fixture, "runtime-containers"), 3);
    assert_eq!(compile_and_call_i32(fixture, "runtime-numbers"), 42);
}

/// M2: a Wisp module compiled by wisp_emit (docs/changes/WISP-COMPILER.md), with test
/// exports that unwrap its values, runs and gives the interpreter's answers.
fn compile_wisp_and_call(module: &str, exports: &str, func: &str) -> i32 {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let source = wisp_compiler::emit_wisp_module(
        &root.join(module),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let dir = std::env::temp_dir().join(format!("wisp_m2_{}_{func}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("program.wisp");
    std::fs::write(&file, format!("{source}\n{exports}")).unwrap();
    compile_and_call_i32(file.to_str().unwrap(), func)
}

const DEMO_EXPORTS: &str = r#"
(fn ints ((a s32) (b s32) (c s32)) value
  (sequence (list-push (list-push (list-push (list-new value) (integer a)) (integer b)) (integer c))))
(fn strs () value
  (sequence (list-push (list-push (list-push (list-new value) (text "a")) (text "b")) (text "c"))))
(fn int-of ((v value)) s32 (value-case v ((integer n) n) (else -1)))
(fn len-of ((v value)) s32 (value-case v ((text s) (string-len s)) (else -1)))
(fn budget () s32 (begin (wisp-start) (global.set $wisp-steps 1000000) 0))
(export (fn t-total () s32 (begin (budget) (int-of (w--demo--total (ints 1 2 39))))))
(export (fn t-join () s32 (begin (budget) (len-of (w--demo--join-all (text ", ") (strs))))))
(export (fn t-classify () s32
  (begin (budget)
    (i32.add (i32.mul 1000 (len-of (w--demo--classify (integer -5))))
      (i32.add (i32.mul 100 (len-of (w--demo--classify (integer 0))))
        (i32.add (i32.mul 10 (len-of (w--demo--classify (integer 500))))
          (len-of (w--demo--classify (integer 5)))))))))
(export (fn t-swapped () s32 (begin (budget) (int-of (w--demo--swapped (integer 1) (integer 2))))))
(fn step-limited ((v value)) s32
  (value-case v ((failure why) (if (string=? why "evaluation step limit") 1 2)) (else 0)))
(export (fn t-mutual () s32 (begin (budget) (step-limited (w--demo--ping (integer 0))))))
; 2000 calls, 2,000,000 items copied: 100 calls fit in 5000 steps, 2000 don't
(export (fn t-copying () s32
  (begin (global.set $wisp-steps 5000)
    (if (i32.eq (step-limited (w--demo--fill (ints 1 2 3) (integer 100))) 0)
      (begin (global.set $wisp-steps 5000)
        (step-limited (w--demo--fill (ints 1 2 3) (integer 2000))))
      3))))
(export (fn t-spin () s32
  (begin (budget)
    (value-case (w--demo--spin (integer 1))
      ((failure why) (if (string=? why "evaluation step limit") 1 2))
      (else 0)))))
"#;

#[test]
fn m2_compiled_wisp_module_runs_with_the_interpreters_answers() {
    let m = "tests/fixtures/wisp-m2/demo.wisp";
    // (total (list 1 2 39)): fold with a top-level fn as a value
    assert_eq!(compile_wisp_and_call(m, DEMO_EXPORTS, "t-total"), 42);
    // (join-all ", " (list "a" "b" "c")) = "a, b, c": a lambda capturing sep
    assert_eq!(compile_wisp_and_call(m, DEMO_EXPORTS, "t-join"), 7);
    // classify -5 0 500 5 = "neg" "zero" "big" "small": lengths 3 4 3 5
    assert_eq!(compile_wisp_and_call(m, DEMO_EXPORTS, "t-classify"), 3435);
    // (define (swapped a b) (let ((a b) (b a)) ...)) of 1 and 2: 10*2 + 1 + 100
    assert_eq!(compile_wisp_and_call(m, DEMO_EXPORTS, "t-swapped"), 121);
    // an infinite loop ends with the step limit, as a failure, never a trap
    assert_eq!(compile_wisp_and_call(m, DEMO_EXPORTS, "t-spin"), 1);
    // copying counts too: 2000 pushes onto a growing list are more than 2000 steps
    assert_eq!(compile_wisp_and_call(m, DEMO_EXPORTS, "t-copying"), 1);
    // mutual recursion ends at the limit too: every compiled function entry charges
    assert_eq!(compile_wisp_and_call(m, DEMO_EXPORTS, "t-mutual"), 1);
}

/// A Wisp contract's `string` crosses a compiled package's boundary as bytes, a packed
/// list<u8> (a Wisp string needn't be UTF-8; a CGRF string must be: 0334). `wire` gives the
/// value a contract's types describe as the package takes it; `unwire` turns an answer back
/// into those terms, so these tests read in the contract's own types.
fn wire(v: pack::abi::Value) -> pack::abi::Value {
    use pack::abi::Value;
    match v {
        Value::String(s) => bytes_value(s.into_bytes()),
        Value::Tuple(xs) => Value::Tuple(xs.into_iter().map(wire).collect()),
        Value::List { elem_type, items } => Value::List {
            elem_type: wire_type(elem_type),
            items: items.into_iter().map(wire).collect(),
        },
        Value::Option { inner_type, value } => Value::Option {
            inner_type: wire_type(inner_type),
            value: value.map(|x| Box::new(wire(*x))),
        },
        Value::Result {
            ok_type,
            err_type,
            value,
        } => Value::Result {
            ok_type: wire_type(ok_type),
            err_type: wire_type(err_type),
            value: value
                .map(|x| Box::new(wire(*x)))
                .map_err(|x| Box::new(wire(*x))),
        },
        Value::Record { type_name, fields } => Value::Record {
            type_name,
            fields: fields.into_iter().map(|(n, x)| (n, wire(x))).collect(),
        },
        other => other,
    }
}

fn bytes_value(bytes: Vec<u8>) -> pack::abi::Value {
    pack::abi::Value::List {
        elem_type: pack::abi::ValueType::U8,
        items: bytes.into_iter().map(pack::abi::Value::U8).collect(),
    }
}

fn wire_type(t: pack::abi::ValueType) -> pack::abi::ValueType {
    use pack::abi::ValueType;
    match t {
        ValueType::String => ValueType::List(Box::new(ValueType::U8)),
        ValueType::List(e) => ValueType::List(Box::new(wire_type(*e))),
        ValueType::Option(e) => ValueType::Option(Box::new(wire_type(*e))),
        ValueType::Result { ok, err } => ValueType::Result {
            ok: Box::new(wire_type(*ok)),
            err: Box::new(wire_type(*err)),
        },
        other => other,
    }
}

fn unwire(v: pack::abi::Value) -> pack::abi::Value {
    use pack::abi::{Value, ValueType};
    match v {
        Value::List {
            elem_type: ValueType::U8,
            items,
        } => Value::String(
            String::from_utf8(
                items
                    .into_iter()
                    .map(|x| match x {
                        Value::U8(b) => b,
                        other => panic!("a byte list holds {other:?}"),
                    })
                    .collect(),
            )
            .expect("these tests' strings are UTF-8"),
        ),
        Value::Tuple(xs) => Value::Tuple(xs.into_iter().map(unwire).collect()),
        Value::List { elem_type, items } => Value::List {
            elem_type: unwire_type(elem_type),
            items: items.into_iter().map(unwire).collect(),
        },
        Value::Option { inner_type, value } => Value::Option {
            inner_type: unwire_type(inner_type),
            value: value.map(|x| Box::new(unwire(*x))),
        },
        Value::Result {
            ok_type,
            err_type,
            value,
        } => Value::Result {
            ok_type: unwire_type(ok_type),
            err_type: unwire_type(err_type),
            value: value
                .map(|x| Box::new(unwire(*x)))
                .map_err(|x| Box::new(unwire(*x))),
        },
        Value::Record { type_name, fields } => Value::Record {
            type_name,
            fields: fields.into_iter().map(|(n, x)| (n, unwire(x))).collect(),
        },
        other => other,
    }
}

fn unwire_type(t: pack::abi::ValueType) -> pack::abi::ValueType {
    use pack::abi::ValueType;
    match t {
        ValueType::List(e) if *e == ValueType::U8 => ValueType::String,
        ValueType::List(e) => ValueType::List(Box::new(unwire_type(*e))),
        ValueType::Option(e) => ValueType::Option(Box::new(unwire_type(*e))),
        ValueType::Result { ok, err } => ValueType::Result {
            ok: Box::new(unwire_type(*ok)),
            err: Box::new(unwire_type(*err)),
        },
        other => other,
    }
}

/// A compiled package with typed exports, called with Pack values (as tests/cgrf.rs).
struct Package {
    store: Store<()>,
    instance: Instance,
    memory: wasmtime::Memory,
}

impl Package {
    fn compile(source: &str, tag: &str) -> Self {
        let dir = std::env::temp_dir().join(format!("wisp_m2_{}_{tag}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("program.wisp");
        std::fs::write(&file, source).unwrap();
        let out = dir.join("program");
        let wasm_path = compile_big(&file, &out);
        let mut config = Config::new();
        config.wasm_tail_call(true);
        let engine = Engine::new(&config).unwrap();
        let module = Module::new(&engine, std::fs::read(wasm_path).unwrap()).unwrap();
        let mut store = Store::new(&engine, ());
        let instance = Instance::new(&mut store, &module, &[]).unwrap();
        let memory = instance.get_memory(&mut store, "memory").unwrap();
        Package {
            store,
            instance,
            memory,
        }
    }

    /// Call `name` with raw input bytes; its status (0 ok, negative refused). A trap fails.
    fn call_bytes(&mut self, name: &str, input: &[u8]) -> i32 {
        let alloc = self
            .instance
            .get_typed_func::<i32, i32>(&mut self.store, "__pack_alloc")
            .unwrap();
        let ptr = alloc
            .call(&mut self.store, input.len().max(1) as i32)
            .unwrap();
        let slots = alloc.call(&mut self.store, 8).unwrap();
        self.memory
            .write(&mut self.store, ptr as usize, input)
            .unwrap();
        self.instance
            .get_typed_func::<(i32, i32, i32, i32), i32>(&mut self.store, name)
            .unwrap()
            .call(&mut self.store, (ptr, input.len() as i32, slots, slots + 4))
            .unwrap_or_else(|e| panic!("{name} trapped on malformed input: {e}"))
    }

    /// Call `name` with `input` in the contract's terms (strings as strings), answering in
    /// them too: see `wire`.
    fn call(&mut self, name: &str, input: pack::abi::Value) -> pack::abi::Value {
        unwire(self.call_granite(name, wire(input)))
    }

    /// Call a test's own Granite export (its strings are Granite strings), as the value is.
    fn call_granite(&mut self, name: &str, input: pack::abi::Value) -> pack::abi::Value {
        let input = pack::encode(&input).unwrap();
        let alloc = self
            .instance
            .get_typed_func::<i32, i32>(&mut self.store, "__pack_alloc")
            .unwrap();
        let ptr = alloc.call(&mut self.store, input.len() as i32).unwrap();
        let slots = alloc.call(&mut self.store, 8).unwrap();
        self.memory
            .write(&mut self.store, ptr as usize, &input)
            .unwrap();
        let status = self
            .instance
            .get_typed_func::<(i32, i32, i32, i32), i32>(&mut self.store, name)
            .unwrap()
            .call(&mut self.store, (ptr, input.len() as i32, slots, slots + 4))
            .unwrap();
        assert_eq!(status, 0, "{name}");
        let mut pl = [0u8; 8];
        self.memory
            .read(&self.store, slots as usize, &mut pl)
            .unwrap();
        let p = u32::from_le_bytes(pl[..4].try_into().unwrap()) as usize;
        let l = u32::from_le_bytes(pl[4..].try_into().unwrap()) as usize;
        let mut out = vec![0; l];
        self.memory.read(&self.store, p, &mut out).unwrap();
        pack::decode(&out).unwrap()
    }
}

/// M2's test: field's eventmodel.wisp compiled with wisp_emit gives, on every case of
/// field's parser corpus, the line `expected` holds (recorded from the interpreter): the
/// compiled module answers as the interpreted one does.
#[test]
fn m2_compiled_eventmodel_parses_field_corpus_as_the_interpreter_does() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join("tests/fixtures/wisp-m2/field-104");
    let source = wisp_compiler::emit_wisp_module(
        &dir.join("summary.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let exports = r#"
(fn budget () s32 (begin (wisp-start) (global.set $wisp-steps 10000000) 0))
(fn text-or ((v value) (why string)) string
  (value-case v ((text s) s) ((failure f) (string-append "failure: " f)) (else why)))
(export (fn t-summary ((t string)) string
  (begin (budget) (text-or (w--summary--summary (text t)) "not text"))))
(export (fn t-covers ((prefix string) (scope string)) string
  (begin (budget)
    (value-case (w--summary--covers (text prefix) (text scope))
      ((boolean b) (if b "true" "false"))
      ((failure f) (string-append "failure: " f))
      (else "not a bool")))))
"#;
    let mut pkg = Package::compile(&format!("{source}\n{exports}"), "eventmodel");
    let corpus = dir.join("corpus");
    let mut got = String::new();
    for name in std::fs::read_to_string(corpus.join("cases"))
        .unwrap()
        .lines()
    {
        let t = std::fs::read_to_string(corpus.join(format!("{name}.txt"))).unwrap();
        let r = match pkg.call_granite("t-summary", Value::String(t)) {
            Value::String(s) => s.replace('\r', "\\r"),
            other => format!("{other:?}"),
        };
        got.push_str(&format!("{name}\t{r}\n"));
    }
    for (prefix, scope) in [
        ("seen/abc", "seen/abc"),
        ("seen/abc", "seen/abc/x"),
        ("seen/abc", "seen/abcd"),
        ("seen/abc", "seen"),
        ("seen/", "seen/x"),
        ("", "seen"),
    ] {
        let r = match pkg.call_granite(
            "t-covers",
            Value::Tuple(vec![
                Value::String(prefix.into()),
                Value::String(scope.into()),
            ]),
        ) {
            Value::String(s) => s,
            other => format!("{other:?}"),
        };
        let shown = if prefix.is_empty() { "''" } else { prefix };
        got.push_str(&format!("scope-covers? {shown} {scope}\t{r}\n"));
    }
    let want = std::fs::read_to_string(corpus.join("expected")).unwrap();
    let (w, g): (Vec<_>, Vec<_>) = (want.lines().collect(), got.lines().collect());
    let diffs: Vec<String> = w
        .iter()
        .zip(&g)
        .filter(|(a, b)| a != b)
        .map(|(a, b)| format!("want {a}\n got {b}"))
        .collect();
    assert!(
        diffs.is_empty() && w.len() == g.len(),
        "{} lines differ (of {}):\n{}",
        diffs.len(),
        w.len(),
        diffs.join("\n")
    );
}

/// M2's measurement (run with --ignored --nocapture): compiled eventmodel's time and
/// steps per event on field's valid.txt, for the numbers colin and tova asked for.
#[test]
#[ignore]
fn m2_measure_compiled_eventmodel() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join("tests/fixtures/wisp-m2/field-104");
    let source = wisp_compiler::emit_wisp_module(
        &dir.join("summary.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let exports = r#"
(fn bench-loop ((t value) (n s32)) s32
  (if (i32.le_s n 0) 0
    (begin (w--summary--summary t) (bench-loop t (i32.sub n 1)))))
(export (fn t-bench ((t string) (n s32)) s32
  (begin (wisp-start) (global.set $wisp-steps 2000000000) (bench-loop (text t) n)
    (i32.sub 2000000000 (global.get $wisp-steps)))))
"#;
    let mut pkg = Package::compile(&format!("{source}\n{exports}"), "measure");
    let t = std::fs::read_to_string(dir.join("corpus/valid.txt")).unwrap();
    for n in [1, 1000, 10000] {
        let start = std::time::Instant::now();
        let steps = pkg.call_granite(
            "t-bench",
            Value::Tuple(vec![Value::String(t.clone()), Value::S32(n)]),
        );
        let el = start.elapsed();
        println!(
            "compiled n={n}: {el:?} total, {:.1} us/event, steps {steps:?}",
            el.as_secs_f64() * 1e6 / n as f64
        );
    }
}

/// M2's boundary: contracted provides as typed exports. Called with Pack values as any
/// caller would: (budget, args...) -> (result R string), then steps-used.
#[test]
fn m2_contracted_provides_are_typed_exports() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let source = wisp_compiler::emit_wisp_module(
        &root.join("tests/fixtures/wisp-m2/contracted.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let mut pkg = Package::compile(&source, "contracted");
    let call = |pkg: &mut Package, f: &str, args: Vec<Value>| {
        pkg.call(
            &format!("wisp:module/contracted.wisp-pkg--contracted--{f}"),
            Value::Tuple(args),
        )
    };
    let ok = |v: Value| match v {
        Value::Result {
            value: Ok(inner), ..
        } => *inner,
        other => panic!("not ok: {other:?}"),
    };
    let err = |v: Value| match v {
        Value::Result {
            value: Err(why), ..
        } => match *why {
            Value::String(s) => s,
            other => panic!("err not a string: {other:?}"),
        },
        other => panic!("not err: {other:?}"),
    };
    let list_s32 = |xs: &[i32]| Value::List {
        elem_type: pack::abi::ValueType::S32,
        items: xs.iter().map(|x| Value::S32(*x)).collect(),
    };
    let list_str = |xs: &[&str]| Value::List {
        elem_type: pack::abi::ValueType::String,
        items: xs.iter().map(|x| Value::String(x.to_string())).collect(),
    };
    let b = Value::S32(1_000_000);
    // lists after the budget (each parameter decoded by its child index, #187)
    assert_eq!(
        ok(call(
            &mut pkg,
            "total",
            vec![b.clone(), list_s32(&[1, 2, 39])]
        )),
        Value::S32(42)
    );
    assert_eq!(
        ok(call(
            &mut pkg,
            "join-all",
            vec![
                b.clone(),
                Value::String(", ".into()),
                list_str(&["a", "b", "c"])
            ]
        )),
        Value::String("a, b, c".into())
    );
    assert_eq!(
        ok(call(&mut pkg, "classify", vec![b.clone(), Value::S32(-3)])),
        Value::String("neg".into())
    );
    // the steps that call used: classify's entry at least
    let used = pkg.call(
        "wisp:module/contracted.wisp-pkg-steps--contracted",
        Value::Tuple(vec![]),
    );
    assert!(matches!(used, Value::S32(n) if n >= 1), "{used:?}");
    // the budget bounds the call: an infinite loop answers the step limit, never traps
    assert_eq!(
        err(call(
            &mut pkg,
            "spin",
            vec![Value::S32(1000), Value::S32(1)]
        )),
        "evaluation step limit"
    );
    // so is its memory (t-fae8e2), and the package answers the next call
    for (name, text) in [
        ("grow", "x".to_string()),
        ("unpack", "x".repeat(10_000_000)),
    ] {
        assert_eq!(
            err(call(&mut pkg, name, vec![b.clone(), Value::String(text)])),
            "evaluation memory limit (256 MiB)"
        );
    }
    assert_eq!(
        ok(call(&mut pkg, "classify", vec![b.clone(), Value::S32(0)])),
        Value::String("zero".into())
    );
    // bytes are cut and joined packed (t-fd7df3): 1.2 MB in 64 KiB pieces, in 1000 steps
    let text: String = ('a'..='z').cycle().take(1_200_000).collect();
    let args = vec![
        Value::S32(1000),
        Value::String(text.clone()),
        Value::S32(65536),
    ];
    assert_eq!(ok(call(&mut pkg, "rejoin", args)), Value::String(text));
    let args = vec![b.clone(), Value::String("abc".into())];
    assert_eq!(
        err(call(&mut pkg, "cut-past", args)),
        "bytes-slice bounds out of range"
    );
    // a result outside its contract is refused, blaming the module
    let why = err(call(&mut pkg, "liar", vec![b.clone(), Value::S32(7)]));
    assert!(
        why.contains("contracted/liar returned a value its contract string doesn't admit"),
        "{why}"
    );
}

/// M2's boundary with records and results: field PR 104's eventmodel compiled on its own,
/// its contracted provides called with Pack values as any caller would. event-parse
/// answers (result event string), event a Pack record; scope-covers? a bool.
#[test]
fn m2_eventmodel_exports_answer_records_and_results() {
    use pack::abi::{Value, ValueType};
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join("tests/fixtures/wisp-m2/field-104");
    let source = wisp_compiler::emit_wisp_module(
        &dir.join("eventmodel.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let mut pkg = Package::compile(&source, "eventmodel-exports");
    let b = Value::S32(10_000_000);
    let text = |n: &str| {
        Value::String(std::fs::read_to_string(dir.join(format!("corpus/{n}.txt"))).unwrap())
    };
    let parse = |pkg: &mut Package, t: Value| {
        // the boundary's (result R string), R being the contract's (result event string)
        match pkg.call(
            "wisp:module/eventmodel.wisp-pkg--eventmodel--event-parse",
            Value::Tuple(vec![
                b.clone(),
                Value::String("id".into()),
                Value::String("sig".into()),
                t,
            ]),
        ) {
            Value::Result { value: Ok(r), .. } => match *r {
                Value::Result { value, .. } => value,
                other => panic!("not the contract's result: {other:?}"),
            },
            other => panic!("the boundary refused: {other:?}"),
        }
    };
    let field = |fields: &[(String, Value)], n: &str| {
        fields
            .iter()
            .find(|(k, _)| k == n)
            .map(|(_, v)| v.clone())
            .unwrap_or_else(|| panic!("no field {n}"))
    };
    let strings = |xs: &[&str]| Value::List {
        elem_type: ValueType::String,
        items: xs.iter().map(|x| Value::String(x.to_string())).collect(),
    };
    // an event: a record with every field, in the record's order and types
    match parse(&mut pkg, text("valid-parents-links")) {
        Ok(e) => match *e {
            Value::Record { type_name, fields } => {
                assert_eq!(type_name, "wr--eventmodel--event");
                let names: Vec<&str> = fields.iter().map(|(k, _)| k.as_str()).collect();
                assert_eq!(
                    names,
                    [
                        "id", "sig", "author", "scope", "kind", "time", "parents", "links", "body"
                    ]
                );
                assert_eq!(field(&fields, "id"), Value::String("id".into()));
                assert_eq!(field(&fields, "sig"), Value::String("sig".into()));
                assert_eq!(field(&fields, "author"), Value::String("a".repeat(64)));
                assert_eq!(field(&fields, "scope"), Value::String("x/a".into()));
                assert_eq!(
                    field(&fields, "time"),
                    Value::String("1700000000000".into())
                );
                assert_eq!(
                    field(&fields, "parents"),
                    strings(&[&"1".repeat(64), &"2".repeat(64)])
                );
                assert_eq!(field(&fields, "links"), strings(&[&"3".repeat(64)]));
            }
            other => panic!("not a record: {other:?}"),
        },
        Err(why) => panic!("refused a valid event: {why:?}"),
    }
    // a text that isn't one canonical event: (err "error: why"), the interpreter's text
    assert_eq!(
        parse(&mut pkg, text("author-short")),
        Err(Box::new(Value::String("error: bad author".into())))
    );
    // scope-covers? answers a bool
    for (prefix, scope, want) in [
        ("seen/abc", "seen/abc/x", true),
        ("seen/abc", "seen/abcd", false),
    ] {
        assert_eq!(
            pkg.call(
                "wisp:module/eventmodel.wisp-pkg--eventmodel--scope-covers_",
                Value::Tuple(vec![
                    b.clone(),
                    Value::String(prefix.into()),
                    Value::String(scope.into())
                ]),
            ),
            Value::Result {
                ok_type: ValueType::Bool,
                err_type: ValueType::String,
                value: Ok(Box::new(Value::Bool(want))),
            }
        );
    }
}

/// lux's condition for M2: malformed input to a compiled export is refused by the export's
/// validating decoder (#184) before any compiled Wisp runs, never a trap or a misread:
/// truncated bytes, a flipped byte anywhere, and well-formed values of the wrong types.
#[test]
fn m2_compiled_export_refuses_malformed_input() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join("tests/fixtures/wisp-m2/field-104");
    let source = wisp_compiler::emit_wisp_module(
        &dir.join("eventmodel.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let mut pkg = Package::compile(&source, "eventmodel-malformed");
    let export = "wisp:module/eventmodel.wisp-pkg--eventmodel--event-parse";
    let text = std::fs::read_to_string(dir.join("corpus/valid.txt")).unwrap();
    let good = pack::encode(&wire(Value::Tuple(vec![
        Value::S32(10_000_000),
        Value::String("id".into()),
        Value::String("sig".into()),
        Value::String(text),
    ])))
    .unwrap();
    assert_eq!(pkg.call_bytes(export, &good), 0, "the well-formed call");
    // every truncation
    for n in 0..good.len() {
        assert!(
            pkg.call_bytes(export, &good[..n]) < 0,
            "truncated to {n} bytes"
        );
    }
    // every single byte flipped: refused, or (where the byte is a string's content, so the
    // value is still well-formed) answered; never a trap (call_bytes fails on one)
    for i in 0..good.len() {
        let mut bad = good.clone();
        bad[i] ^= 0xff;
        let status = pkg.call_bytes(export, &bad);
        assert!(status <= 0, "byte {i}: status {status}");
    }
    // well-formed values of the wrong types or arity
    for wrong in [
        Value::Tuple(vec![]),
        Value::Tuple(vec![Value::S32(1), Value::String("id".into())]),
        Value::Tuple(vec![
            Value::String("budget".into()),
            Value::String("id".into()),
            Value::String("sig".into()),
            Value::String("text".into()),
        ]),
        Value::Tuple(vec![
            Value::S32(1),
            Value::S32(2),
            Value::String("sig".into()),
            Value::String("text".into()),
        ]),
        Value::String("not a tuple".into()),
    ] {
        let bytes = pack::encode(&wrong).unwrap();
        assert!(pkg.call_bytes(export, &bytes) < 0, "{wrong:?}");
    }
}

/// Package sizes (run with --ignored --nocapture): a module compiled alone, as Granite writes
/// it and after `wasm-opt -Oz` (when wasm-opt is on PATH), for the direct-builtins work: what
/// the runtime costs a package that calls no builtin, against modules that call several.
#[test]
#[ignore]
fn measure_compiled_package_sizes() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    for (name, module) in [
        ("trivial", "tests/fixtures/wisp-m2/trivial.wisp"),
        ("contracted", "tests/fixtures/wisp-m2/contracted.wisp"),
        (
            "eventmodel",
            "tests/fixtures/wisp-m2/field-104/eventmodel.wisp",
        ),
    ] {
        let source = wisp_compiler::emit_wisp_module(
            &root.join(module),
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
        .expect("emit");
        let dir = std::env::temp_dir().join(format!("wisp_size_{}_{name}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("program.wisp");
        std::fs::write(&file, &source).unwrap();
        let out = dir.join("program");
        let wasm = compile_big(&file, &out);
        let raw = std::fs::metadata(&wasm).unwrap().len();
        let opt = dir.join("opt.wasm");
        let optimized = std::process::Command::new("wasm-opt")
            .args([
                "-Oz",
                "--enable-tail-call",
                "--enable-bulk-memory",
                "--enable-multimemory",
            ])
            .arg(&wasm)
            .arg("-o")
            .arg(&opt)
            .status()
            .ok()
            .filter(|s| s.success())
            .map(|_| std::fs::metadata(&opt).unwrap().len());
        println!("{name}: {raw} bytes, wasm-opt -Oz {optimized:?}");
    }
}

/// Number literals compiled as the Wisp reader reads them (each answer is what the
/// interpreter prints for the same form): suffixed integers, floats, and std/str's u64->string,
/// whose 10u64 reached the emitter as a symbol and compiled to a builtin value.
#[test]
fn compiled_number_literals_are_the_readers() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let source = wisp_compiler::emit_wisp_module(
        &root.join("tests/fixtures/wisp-m2/literals.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let exports = r#"
(fn shown ((v value)) string (begin (wisp-start) (show v)))
(fn budget () s32 (begin (wisp-start) (global.set $wisp-steps 1000000) 0))
(export (fn t-wide () string (begin (budget) (shown (w--literals--wide)))))
(export (fn t-float () string (begin (budget) (shown (w--literals--float)))))
(export (fn t-single () string (begin (budget) (shown (w--literals--single)))))
(export (fn t-unsigned () string (begin (budget) (shown (w--literals--unsigned)))))
(export (fn t-digits () string (begin (budget) (shown (w--literals--digits)))))
(export (fn t-several () string (begin (budget) (shown (w--literals--several)))))
(export (fn t-quoted () string (begin (budget) (shown (w--literals--quoted)))))
(export (fn t-casts () string (begin (budget) (shown (w--literals--casts)))))
(export (fn t-misfit () string (begin (budget) (shown (w--literals--misfit)))))
"#;
    let mut pkg = Package::compile(&format!("{source}\n{exports}"), "literals");
    for (f, want) in [
        ("t-wide", "5000000001s64"),
        ("t-float", "5f64"),
        ("t-single", "2.5f32"),
        ("t-unsigned", "10u64"),
        ("t-digits", "\"1234567890123\""),
        ("t-quoted", "(1 10u64 2.5f64)"),
        ("t-several", "(true false (true) 6 7)"),
        ("t-casts", "(5000000000u64 5u32 1u16 #<u8 255> #<u8 44> 97)"),
        ("t-misfit", "error: integer out of u8 range"),
    ] {
        assert_eq!(
            pkg.call(f, Value::Tuple(vec![])),
            Value::String(want.into()),
            "{f}"
        );
    }
}

/// Float literals that are an infinity or a NaN compile to the value the
/// interpreter reads for them.
#[test]
fn compiled_nonfinite_literals_are_the_readers() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let source = wisp_compiler::emit_wisp_module(
        &root.join("tests/fixtures/wisp-m2/nonfinite.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let exports = r#"
(fn shown ((v value)) string (begin (wisp-start) (show v)))
(fn budget () s32 (begin (wisp-start) (global.set $wisp-steps 1000000) 0))
(export (fn t-big () string (begin (budget) (shown (w--nonfinite--big)))))
(export (fn t-inf () string (begin (budget) (shown (w--nonfinite--inf)))))
(export (fn t-nan () string (begin (budget) (shown (w--nonfinite--nan)))))
(export (fn t-small () string (begin (budget) (shown (w--nonfinite--small)))))
"#;
    let mut pkg = Package::compile(&format!("{source}\n{exports}"), "nonfinite");
    // what the interpreter (theater-repl v0.1.71) reads for each
    for (f, literal, want) in [
        ("t-big", "1.0e999", "inff64"),
        ("t-inf", "-infinityf64", "-inff64"),
        ("t-nan", "nanf64", "nanf64"),
        ("t-small", "1.0e999f32", "inff32"),
    ] {
        assert_eq!(
            pkg.call(f, Value::Tuple(vec![])),
            Value::String(want.into()),
            "{f}: {literal}"
        );
    }
}

/// Compiled Wisp M3: a module calling host functions compiles to a package whose imports are
/// exactly the interfaces it calls (the filesystem, and granite-crypto, composed in at build
/// time): host-filesystem.wisp and host-crypto.wisp are included, host-keys.wisp is not.
#[test]
fn m3_a_package_imports_exactly_the_interfaces_it_calls() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let source = wisp_compiler::emit_wisp_module(
        &root.join("tests/fixtures/wisp-m2/hostcalls.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let dir = std::env::temp_dir().join(format!("wisp_m3_{}_imports", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("program.wisp");
    std::fs::write(&file, &source).unwrap();
    let out = dir.join("program");
    let wasm = compile_big(&file, &out);
    let engine = Engine::new(Config::new().wasm_tail_call(true)).unwrap();
    let module = Module::new(&engine, std::fs::read(wasm).unwrap()).unwrap();
    let interfaces: std::collections::BTreeSet<String> =
        module.imports().map(|i| i.module().to_string()).collect();
    assert_eq!(
        interfaces.into_iter().collect::<Vec<_>>(),
        ["granite:crypto/core", "theater:simple/filesystem"],
        "the package imports only what it calls"
    );
}

/// Compiled Wisp M3: a contract may name a record a required module declares (eventmodel's
/// event, as store.wisp's contracts will). It crosses as eventmodel's Granite record, both
/// ways: parse answers one, author-of takes one back.
#[test]
fn m3_a_required_modules_record_crosses_the_boundary() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join("tests/fixtures/wisp-m2/field-104");
    let source = wisp_compiler::emit_wisp_module(
        &dir.join("wrapper.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let mut pkg = Package::compile(&source, "wrapper");
    let text = std::fs::read_to_string(dir.join("corpus/valid.txt")).unwrap();
    let b = Value::S32(10_000_000);
    let event = match pkg.call(
        "wisp:module/wrapper.wisp-pkg--wrapper--parse",
        Value::Tuple(vec![b.clone(), Value::String(text)]),
    ) {
        Value::Result { value: Ok(r), .. } => match *r {
            Value::Result { value: Ok(e), .. } => *e,
            other => panic!("not an event: {other:?}"),
        },
        other => panic!("refused: {other:?}"),
    };
    assert!(
        matches!(&event, Value::Record { type_name, .. } if type_name == "wr--eventmodel--event"),
        "{event:?}"
    );
    assert_eq!(
        pkg.call(
            "wisp:module/wrapper.wisp-pkg--wrapper--author-of",
            Value::Tuple(vec![b, event]),
        ),
        Value::Result {
            ok_type: pack::abi::ValueType::String,
            err_type: pack::abi::ValueType::String,
            value: Ok(Box::new(Value::String("a".repeat(64)))),
        }
    );
}

/// Import sets compile as the interpreter binds them (docs/changes/WISP-MODULES.md): two
/// modules that both provide `size` and `mk`, one prefixed and one through only-in, and a
/// record used as a type and a pattern under its own name.
#[test]
fn import_sets_resolve_a_clash_compiled() {
    let m = "tests/fixtures/wisp-m2/imports/user.wisp";
    let exports = r#"
(fn int-of ((v value)) s32 (value-case v ((integer n) n) (else -1)))
(export (fn t-sizes () s32
  (begin (wisp-start) (global.set $wisp-steps 1000000) (int-of (w--user--sizes)))))
(export (fn t-boxes () s32
  (begin (wisp-start) (global.set $wisp-steps 1000000) (int-of (w--user--boxes)))))
"#;
    assert_eq!(compile_wisp_and_call(m, exports, "t-sizes"), 12);
    assert_eq!(compile_wisp_and_call(m, exports, "t-boxes"), 7);
}

/// What the interpreter's require refuses, the compiler does too, naming the module.
#[test]
fn bad_import_sets_are_refused_compiled() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = std::env::temp_dir().join(format!("wisp_imports_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    for f in ["one.wisp", "two.wisp"] {
        std::fs::copy(
            root.join("tests/fixtures/wisp-m2/imports").join(f),
            dir.join(f),
        )
        .unwrap();
    }
    for (requires, error) in [
        (
            r#"(require wrong "./one.wisp")"#,
            "bad: required source did not define module wrong",
        ),
        (
            r#"(require (only-in (prefix-in a/ one) size) "./one.wisp")"#,
            "bad: only-in: module one does not provide size",
        ),
        (
            r#"(require (only-in one 42) "./missing.wisp")"#,
            "bad: only-in expects symbols after the module",
        ),
        (
            "(require one \"./one.wisp\") (require two \"./two.wisp\")",
            "bad: conflicting import: size from one and two; rename one side, like (require (prefix-in two/ two)), or take only some names with only-in",
        ),
        (
            "(require (only-in one nope) \"./one.wisp\")",
            "bad: only-in: module one does not provide nope",
        ),
        (
            "(require (rename-in one (size s)) \"./one.wisp\")",
            "bad: require expects a module name, (only-in MODULE name ...) or (prefix-in PREFIX MODULE)",
        ),
    ] {
        let file = dir.join("bad.wisp");
        std::fs::write(
            &file,
            format!("(module bad (provide f) {requires} (define f (lambda () 1)))"),
        )
        .unwrap();
        let got = wisp_compiler::emit_wisp_module(
            &file,
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        );
        assert_eq!(got.err().map(|e| e.to_string()).as_deref(), Some(error));
    }
    std::fs::write(
        dir.join("bridge.wisp"),
        r#"(module bridge (require (prefix-in x/ one) "./one.wisp") (provide x/box))"#,
    )
    .unwrap();
    std::fs::write(
        dir.join("client.wisp"),
        r#"(module client (require (only-in bridge x/box x/box.w) "./bridge.wisp")
        (define (run) (x/box.w (x/box 7))))"#,
    )
    .unwrap();
    wisp_compiler::emit_wisp_module(
        &dir.join("client.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("re-exported accessor");
    std::fs::remove_dir_all(&dir).unwrap();
}

#[test]
fn private_and_imported_macros_expand_in_their_definition_modules() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = std::env::temp_dir().join(format!("wisp_macros_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let write = |name: &str, text: &str| std::fs::write(dir.join(name), text).unwrap();
    let check = r#"(module check (provide check)
        (define (helper x) (+ x 2))
        (define-syntax inner (syntax-rules () ((_ e) (helper e))))
        (define-syntax check (syntax-rules () ((_ e) (inner e)))))"#;
    let bridge =
        r#"(module bridge (provide c/check) (require (prefix-in c/ check) "./check.wisp"))"#;
    let app = r#"(module app
        (provide (contract-out (f (-> s32 s32))))
        (require (prefix-in p/ (only-in bridge c/check)) "./bridge.wisp")
        (define (helper x) 999)
        (define (f x) (p/c/check x)))"#;
    write("check.wisp", check);
    write("bridge.wisp", bridge);
    write("app.wisp", app);
    let local = r#"(module local
        (provide (contract-out (answer (-> s32 s32))))
        (defmacro inc (x) `(+ ,x 1))
        (define-syntax add-two (syntax-rules ()
          ((_ e) (let (tmp 2) (+ tmp e)))))
        (define (answer tmp)
          (let ((tmp (inc tmp)) (original tmp))
            ((lambda (f) (f)) (lambda () (add-two (+ tmp original)))))))"#;
    write("local.wisp", local);
    let image = wisp_compiler::interpreter::InterpreterImage::load(compile_big(
        &root.join("../interpreter/evaluator.wisp"),
        &dir.join("session"),
    ))
    .unwrap();
    let mut session = image.session().unwrap();
    let result = session
        .evaluate(&format!("{local} (require local) (answer 20)"))
        .unwrap();
    assert_eq!(result, "43");
    let source = wisp_compiler::emit_wisp_module(
        &dir.join("local.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let mut pkg = Package::compile(&source, "local");
    match pkg.call(
        "wisp:module/local.wisp-pkg--local--answer",
        Value::Tuple(vec![Value::S32(1_000_000), Value::S32(20)]),
    ) {
        Value::Result { value: Ok(x), .. } => assert_eq!(*x, Value::S32(43)),
        other => panic!("{other:?}"),
    }
    for (source, expected) in [
        (
            "(module bad (define (f v) (let (v2) v2)))",
            "invalid let binding",
        ),
        (
            "(module bad (define (f v) (+ v (let ((x 1) (x 2)) x))))",
            "duplicate let binding",
        ),
        (
            "(module bad (define broken (+ 1 (let (x) 1))))",
            "invalid let binding",
        ),
        ("(module bad (define (f x x) x))", "duplicate parameter"),
        (
            "(module bad (provide (contract-out (f (-> s32) extra))) (define (f) 1))",
            "contract-out expects (name contract) entries",
        ),
    ] {
        write("bad.wisp", source);
        let err = wisp_compiler::emit_wisp_module(
            &dir.join("bad.wisp"),
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
        .expect_err("invalid module")
        .to_string();
        assert!(err.contains(expected), "{err}");
    }
    let provider = r#"(module provider (provide make-f)
        (record pt (x s32))
        (define-syntax make-f (syntax-rules ()
          ((_ g) (begin (define hidden 7)
                   (begin (define (g n) (+ hidden (pt.x (pt n))))))))))"#;
    let client = r#"(module client (provide (contract-out (f (-> s32 s32))))
        (require provider "./provider.wisp")
        (record pt (y s32)) (make-f f) (define hidden 999))"#;
    write("provider.wisp", provider);
    write("client.wisp", client);
    let mut differential = image.session().unwrap();
    assert_eq!(
        differential
            .evaluate(&format!("{provider} {client} (require client) (f 20)"))
            .unwrap(),
        "27"
    );
    let generated = wisp_compiler::emit_wisp_module(
        &dir.join("client.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .unwrap();
    let mut client_pkg = Package::compile(&generated, "client");
    match client_pkg.call(
        "wisp:module/client.wisp-pkg--client--f",
        Value::Tuple(vec![Value::S32(1_000_000), Value::S32(20)]),
    ) {
        Value::Result { value: Ok(x), .. } => assert_eq!(*x, Value::S32(27)),
        other => panic!("{other:?}"),
    }
    let interpreted = session
        .evaluate(&format!("{check} {bridge} {app} (require app) (f 40)"))
        .unwrap();
    assert_eq!(interpreted, "42");
    let build = |name: &str| {
        wisp_compiler::emit_wisp_module(
            &dir.join(name),
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
    };
    let mut pkg = Package::compile(&build("app.wisp").unwrap(), "app");
    match pkg.call(
        "wisp:module/app.wisp-pkg--app--f",
        Value::Tuple(vec![Value::S32(1_000_000), Value::S32(40)]),
    ) {
        Value::Result { value: Ok(x), .. } => assert_eq!(*x, Value::S32(42)),
        other => panic!("{other:?}"),
    }
    assert_eq!(
        build("check.wisp").unwrap_err(),
        "check: compiled modules cannot export macro check"
    );
    write(
        "bad.wisp",
        "(module bad (provide inc) (defmacro inc (x) `(+ ,x 1)))",
    );
    assert!(build("bad.wisp").unwrap_err().contains("defmacro"));
    std::fs::remove_dir_all(&dir).unwrap();
}

/// A non-lambda define is one value, evaluated once (as the interpreter does at load): module
/// state a function changes is seen by the next call. field's paths.wisp keeps its store
/// directory this way; a fresh value each use lost it.
#[test]
fn a_defines_value_is_kept_across_calls() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let source = wisp_compiler::emit_wisp_module(
        &root.join("tests/fixtures/wisp-m2/state.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let mut pkg = Package::compile(&source, "state");
    let b = Value::S32(1_000_000);
    let ok = |v: Value| match v {
        Value::Result { value: Ok(x), .. } => *x,
        other => panic!("{other:?}"),
    };
    let dir = |pkg: &mut Package| {
        ok(pkg.call(
            "wisp:module/state.wisp-pkg--state--dir",
            Value::Tuple(vec![b.clone()]),
        ))
    };
    assert_eq!(dir(&mut pkg), Value::String("field".into()));
    ok(pkg.call(
        "wisp:module/state.wisp-pkg--state--set-dir",
        Value::Tuple(vec![b.clone(), Value::String("var/node".into())]),
    ));
    assert_eq!(dir(&mut pkg), Value::String("var/node".into()));
}

/// A define that fails as the package starts fails it for good, as a failing define fails the
/// interpreter's require: every export answers the load's failure, every time, even one that
/// doesn't touch the define (lux).
#[test]
fn a_failing_define_fails_the_whole_package() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let source = wisp_compiler::emit_wisp_module(
        &root.join("tests/fixtures/wisp-m2/brokendef.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect("emit");
    let mut pkg = Package::compile(&source, "brokendef");
    for _ in 0..2 {
        match pkg.call(
            "wisp:module/brokendef.wisp-pkg--brokendef--fine",
            Value::Tuple(vec![Value::S32(1_000_000), Value::S32(7)]),
        ) {
            Value::Result {
                value: Err(why), ..
            } => assert_eq!(
                *why,
                Value::String(
                    "cannot load module brokendef: car/cdr expects a nonempty list".into()
                )
            ),
            other => panic!("a broken package answered {other:?}"),
        }
    }
}

/// The interpreter's reader says the same (test_interpreter_unclosed_module_names_the_define).
#[test]
fn an_unclosed_define_in_a_module_is_named() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let file = std::env::temp_dir().join(format!("wisp_swallowed_{}.wisp", std::process::id()));
    std::fs::write(
        &file,
        "(module m
  (define q '(define x 1))
  (define-syntax d (syntax-rules () ((_ n) (define n 1))))
  (define (f x)
    (car x)
  (define b 3))
",
    )
    .unwrap();
    let error = wisp_compiler::emit_wisp_module(
        &file,
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect_err("an unclosed module");
    std::fs::remove_file(&file).unwrap();
    let error = format!("{error:#}");
    assert!(error.contains("1 | (module m"), "{error}");
    assert!(
        error.contains(
            "define b (line 6, column 3) is inside define f (line 4, column 3), so a ')' is missing between them"
        ),
        "{error}"
    );
}

#[test]
fn an_unclosed_paren_in_a_module_is_an_error() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let file = std::env::temp_dir().join(format!("wisp_unclosed_{}.wisp", std::process::id()));
    std::fs::write(&file, "(module m\n  (define (f x) x)\n").unwrap();
    let error = wisp_compiler::emit_wisp_module(
        &file,
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .expect_err("an unclosed module");
    std::fs::remove_file(&file).unwrap();
    let error = format!("{error:#}");
    assert!(error.contains("unclosed parenthesis"), "{error}");
    assert!(error.contains("1 | (module m"), "no snippet: {error}");
}

/// Write FILES to a directory of their own, for a test that compiles them.
fn module_files(tag: &str, files: &[(&str, &str)]) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("wisp_{tag}_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    for (name, text) in files {
        std::fs::write(dir.join(name), text).unwrap();
    }
    dir
}

/// What a module provides is the same compiled as interpreted (t-060483;
/// test_interpreter_a_provided_record_brings_its_accessors): a record's accessors come with
/// it, a value is one, and a provide may be something the module required.
#[test]
fn compiled_provides_are_the_interpreters() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = module_files(
        "provides",
        &[
            (
                "shapes.wisp",
                "(module shapes (provide point origin) (record point (x s32) (y s32)) (define origin (point 0 7)))",
            ),
            (
                "again.wisp",
                "(module again (provide a/point a/origin) (require (prefix-in a/ shapes) \"./shapes.wisp\"))",
            ),
            (
                "user.wisp",
                "(module user (provide direct through) (require shapes \"./shapes.wisp\") (require again \"./again.wisp\")
                   (define direct (lambda () (+ (point.x (point 3 4)) (point.y origin))))
                   (define through (lambda () (+ (a/point.x (a/point 5 6)) (a/point.y a/origin)))))",
            ),
            (
                "missing.wisp",
                "(module missing (provide f nope) (define f (lambda () 1)))",
            ),
        ],
    );
    let emit = |file: &str| {
        wisp_compiler::emit_wisp_module(
            &dir.join(file),
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
    };
    let exports = r#"
(fn shown ((v value)) string (begin (wisp-start) (show v)))
(fn budget () s32 (begin (wisp-start) (global.set $wisp-steps 1000000) 0))
(export (fn t-direct () string (begin (budget) (shown (w--user--direct)))))
(export (fn t-through () string (begin (budget) (shown (w--user--through)))))
"#;
    let mut pkg = Package::compile(
        &format!("{}\n{exports}", emit("user.wisp").unwrap()),
        "provides",
    );
    for (f, want) in [("t-direct", "10"), ("t-through", "12")] {
        assert_eq!(
            pkg.call(f, pack::abi::Value::Tuple(vec![])),
            pack::abi::Value::String(want.into()),
            "{f}"
        );
    }
    assert_eq!(
        emit("missing.wisp").unwrap_err(),
        "module missing provides undefined name nope"
    );
    std::fs::remove_dir_all(&dir).unwrap();
}

/// `#"..."#` is the same string compiled as interpreted (t-898007).
#[test]
fn compiled_raw_strings_are_their_text() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = module_files(
        "raw_strings",
        &[
            (
                "raw.wisp",
                "(module raw (provide manifest ends quoted)
                   (define manifest (lambda () #\"name = \"x\"\n\\n = 'é'\n\"#))
                   (define ends (lambda () ##\"a \"# b\\\"##))
                   (define quoted (lambda () (quote (#\"\"\"# b)))))",
            ),
            ("open.wisp", "(module open\n  (define s #\"abc\"))\n"),
        ],
    );
    let emit = |file: &str| {
        wisp_compiler::emit_wisp_module(
            &dir.join(file),
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
    };
    let exports = r#"
(fn shown ((v value)) string (begin (wisp-start) (show v)))
(fn budget () s32 (begin (wisp-start) (global.set $wisp-steps 1000000) 0))
(export (fn t-manifest () string (begin (budget) (shown (w--raw--manifest)))))
(export (fn t-ends () string (begin (budget) (shown (w--raw--ends)))))
(export (fn t-quoted () string (begin (budget) (shown (w--raw--quoted)))))
"#;
    let mut pkg = Package::compile(
        &format!("{}\n{exports}", emit("raw.wisp").unwrap()),
        "raw_strings",
    );
    for (f, want) in [
        ("t-manifest", r#""name = \"x\"\n\\n = 'é'\n""#),
        ("t-ends", r##""a \"# b\\""##),
        ("t-quoted", r#"("\"" b)"#),
    ] {
        assert_eq!(
            pkg.call(f, pack::abi::Value::Tuple(vec![])),
            pack::abi::Value::String(want.into()),
            "{f}"
        );
    }
    let error = emit("open.wisp").unwrap_err();
    std::fs::remove_dir_all(&dir).unwrap();
    assert!(
        error.contains("unterminated raw string: no '\"#' closes the one that opens here"),
        "{error}"
    );
    assert!(error.contains("open.wisp:2:13"), "{error}");
}

/// A compiled module's provide that the interpreted code requiring it couldn't be given is
/// refused as the bundle is built, not left an unbound symbol when it runs (t-060483).
#[test]
fn a_provide_a_package_cannot_export_is_refused() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let module = |provides: &str, forms: &str| {
        format!(
            "(module m (provide {provides} (contract-out (one (-> s32)))) {forms} (define one (lambda () 1)))"
        )
    };
    let dir = module_files(
        "exports",
        &[(
            "shapes.wisp",
            "(module shapes (provide point) (record point (x s32)))",
        )],
    );
    let package = |text: String| {
        std::fs::write(dir.join("m.wisp"), text).unwrap();
        wisp_compiler::wisp_package(
            &dir.join("m.wisp"),
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
            &[],
        )
        .map(|p| p.records.len())
    };
    for (provides, forms, why) in [
        (
            "plain",
            "(define plain (list 1 2))",
            "module m can't be compiled as it provides plain, a value: interpreted code would get a copy. Provide a function that gives it, with a contract",
        ),
        (
            "two",
            "(define two (lambda () 2))",
            "module m can't be compiled as every function it provides needs a contract (contract-out): two has none",
        ),
        (
            "point",
            "(require shapes \"./shapes.wisp\")",
            "module m can't be compiled as it provides point, which module m only requires: require it from the module that defines it",
        ),
        (
            "r.a",
            "(record r (a s32))",
            "module m can't be compiled as it provides r.a without its record: provide r",
        ),
    ] {
        assert_eq!(
            package(module(provides, forms)).unwrap_err(),
            why,
            "{provides}"
        );
    }
    // a record, with or without its accessors named, is fine
    for provides in ["r", "r r.a", "r.a r"] {
        assert_eq!(package(module(provides, "(record r (a s32))")), Ok(1));
    }
    std::fs::remove_dir_all(&dir).unwrap();
}

/// Unsigned literals and fields, and an untyped list for a typed field, compiled, and a
/// record with them crossing the package's boundary both ways (t-a445ff, t-c5cc8b).
#[test]
fn unsigned_fields_and_plain_lists_cross_the_boundary() {
    use pack::abi::{Value, ValueType};
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = module_files(
        "unsigned",
        &[(
            "m.wisp",
            "(module m
               (provide r (contract-out (make (-> u32 r)) (bump (-> r u32)) (wide (-> u16 u64 u64)) (off (-> u32))))
               (record r (n u32) (names list<string>) (small u16) (big u64))
               (define make (lambda (n) (r (+ n 1u32) (list \"x\" \"y\") 7u16 8)))
               (define bump (lambda (x) (+ (r.n x) 4294967295u32)))
               (define wide (lambda (a b) (+ (u64 a) b)))
               (define off (lambda () 5)))",
        )],
    );
    let source = wisp_compiler::emit_wisp_module(
        &dir.join("m.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .unwrap();
    let mut pkg = Package::compile(&source, "unsigned");
    let mut call = |f: &str, args: Vec<Value>| {
        let mut all = vec![Value::S32(1_000_000)];
        all.extend(args);
        match pkg.call(
            &format!("wisp:module/m.wisp-pkg--m--{f}"),
            Value::Tuple(all),
        ) {
            Value::Result { value, .. } => value.map(|v| *v).map_err(|v| *v),
            other => panic!("{other:?}"),
        }
    };
    let made = call("make", vec![Value::U32(4_000_000_000)]).unwrap();
    let Value::Record { fields, .. } = &made else {
        panic!("{made:?}")
    };
    let values: Vec<Value> = fields.iter().map(|(_, v)| v.clone()).collect();
    assert_eq!(
        values,
        [
            Value::U32(4_000_000_001),
            Value::List {
                elem_type: ValueType::String,
                items: vec![Value::String("x".into()), Value::String("y".into())],
            },
            Value::U16(7),
            Value::U64(8),
        ]
    );
    assert_eq!(call("bump", vec![made]), Ok(Value::U32(4_000_000_000)));
    assert_eq!(
        call("wide", vec![Value::U16(65535), Value::U64(u64::MAX)]),
        Ok(Value::U64(65534))
    );
    // an s32 isn't a u32, as at the interpreter's contract
    assert_eq!(
        call("off", vec![]),
        Err(Value::String(
            "m/off returned a value its contract u32 doesn't admit".into()
        ))
    );
    std::fs::remove_dir_all(&dir).unwrap();
}

/// Nested conds use the same linked target. A forward definition selects
/// the ordinary call reading even inside a lifted lambda.
#[test]
fn nested_cond_selects_the_linked_reading() {
    let nested = (0..24).fold("42".to_owned(), |body, _| format!("(cond (begin {body}))"));
    for (tag, definition, want) in [("builtin", "", 0), ("shadowed", "(define (cond x) x)", 42)] {
        let module = format!(
            "(module m (provide f)
            (define (f begin) ((lambda () {nested}))) {definition})"
        );
        let dir = module_files(tag, &[("m.wisp", &module)]);
        let exports = r#"(export (fn probe () s32
          (begin (wisp-start) (global.set $wisp-steps 1000000)
            (value-case (w--m--f (boolean 0)) ((integer n) n) ((sequence xs) (list-len xs)) (else -1)))))"#;
        assert_eq!(
            compile_wisp_and_call(dir.join("m.wisp").to_str().unwrap(), exports, "probe"),
            want,
            "{tag}"
        );
        std::fs::remove_dir_all(dir).unwrap();
    }
}

/// A nested pattern compiled answers as interpreted (tests/interpreter.rs,
/// test_interpreter_match_nested_patterns), errors too (t-43897d).
#[test]
fn nested_patterns_match_compiled() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let cases = [
        ("((lambda (match) (cond (match 1) (else 2))) true)", "1"),
        ("((lambda (if) (cond (if) (else 2))) 7)", "7"),
        ("((lambda (begin) (cond (begin 7))) true)", "7"),
        ("((lambda (let) (cond (let 7))) true)", "7"),
        ("((lambda (lambda) (cond (lambda 7))) true)", "7"),
        ("(let (cond (lambda (x) x)) (cond (if true 3 4)))", "3"),
        // Lower malformed control syntax to delayed errors. The inactive
        // branch must neither execute nor force a compiler diagnostic.
        ("(if true 42 (let (x) 1))", "42"),
        ("(if true 42 (let ((x 1) (x 2)) x))", "42"),
        ("(if true 42 (let loop ((i 0)) i))", "42"),
        ("(if true 42 (lambda))", "42"),
        ("(if true 42 (lambda (x x) 2))", "42"),
        ("(if true 42 (lambda (1) 2))", "42"),
        ("(if true 42 (match missing (_ 1 2)))", "42"),
        (
            "(if false 42 (lambda (x x) 2))",
            "error: duplicate parameter",
        ),
        (
            "(if false 42 (let ((x 1) (x 2)) x))",
            "error: duplicate let binding",
        ),
        (
            "(match (ok (point 3 4)) ((ok (point a b)) (+ a b)) ((err e) 0))",
            "7",
        ),
        (
            "(match (err \"x\") ((ok (point a b)) (+ a b)) ((err e) e))",
            "\"x\"",
        ),
        (
            "(match (ok (ok (point 3 4))) ((ok (ok (point a b))) (- a b)) ((ok (err e)) 0))",
            "-1",
        ),
        ("(match (ok (err 5)) ((ok (ok n)) n) ((ok (err n)) n))", "5"),
        (
            "(match (ok (err 2)) ((ok (ok n)) n) ((ok other) other))",
            "(err 2)",
        ),
        (
            "(match (ok (err 2)) ((ok (ok n)) n))",
            "error: no matching variant case",
        ),
        (
            "((match (ok (ok 2)) ((ok (ok n)) (lambda (x) (+ x n)))) 40)",
            "42",
        ),
        // in a lambda, a nested binding hides the define it is named after
        (
            "((lambda (r) (match r ((ok (point c0 b)) c0))) (ok (point 8 9)))",
            "8",
        ),
        (
            "(match (ok (point 1 2)) ((err e) 1) ((ok (circle r)) 1))",
            "error: unknown variant case in match: (circle r)",
        ),
        (
            "(match (ok (point 1 2)) ((ok (point a)) 1))",
            "error: wrong number of pattern bindings: (point a)",
        ),
        (
            "(match (ok 1) ((ok (point a b)) 1))",
            "error: match expects an option, result, variant, or record: (point a b)",
        ),
    ];
    let mut defines = String::new();
    let mut exports = String::from(
        "(fn budget () s32 (begin (wisp-start) (global.set $wisp-steps 1000000) 0))\n",
    );
    for (i, (source, _)) in cases.iter().enumerate() {
        defines += &format!("(define c{i} (lambda () {source}))\n");
        exports += &format!("(export (fn t-{i} () string (begin (budget) (show (w--m--c{i})))))\n");
    }
    let module = |defines: &str| {
        format!("(module m (provide c0) (record point (x s32) (y s32))\n{defines})")
    };
    let dir = module_files("nested_patterns", &[("m.wisp", &module(&defines))]);
    let emit = || {
        wisp_compiler::emit_wisp_module(
            &dir.join("m.wisp"),
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
    };
    let mut pkg = Package::compile(
        &format!("{}\n{exports}", emit().unwrap()),
        "nested_patterns",
    );
    let evaluator = compile_big(
        &root.join("../interpreter/evaluator.wisp"),
        &dir.join("evaluator"),
    );
    let mut session = wisp_compiler::interpreter::Interpreter::load(evaluator).unwrap();
    session.evaluate("(record point (x s32) (y s32))").unwrap();
    for (i, (source, want)) in cases.iter().enumerate() {
        assert_eq!(session.evaluate(source).unwrap(), *want, "{source}");
        assert_eq!(
            pkg.call(&format!("t-{i}"), pack::abi::Value::Tuple(vec![])),
            pack::abi::Value::String((*want).into()),
            "{source}"
        );
    }
    // what is wrong whatever the value is refused as it compiles, in the interpreter's words
    for (source, why) in [
        (
            "(match (ok 1) ((ok (ok 7)) 1))",
            "match expects a name or a pattern, not 7: (ok 7)",
        ),
        (
            "(match (ok 1) ((ok ()) 1))",
            "match expects a case pattern: ()",
        ),
        (
            "(match (ok 1) ((ok (point a a)) 1))",
            "duplicate binding in match: (ok (point a a))",
        ),
    ] {
        let text = module(&format!("(define c0 (lambda () {source}))"));
        std::fs::write(dir.join("m.wisp"), text).unwrap();
        let error = emit().unwrap_err();
        assert!(error.contains(why), "{source}: {error}");
    }
    std::fs::remove_dir_all(&dir).unwrap();
}

/// `_` in a compiled pattern takes any field and binds nothing, as interpreted
/// (tests/interpreter.rs, test_interpreter_match_wildcards; t-c53965).
#[test]
fn wildcards_match_compiled() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let cases = [
        ("(match (point 1 2) ((point _ _) 1))", "1"),
        ("(match (point 1 2) ((point _ y) y))", "2"),
        (
            "(match (ok (point 1 2)) ((ok (point _ _)) 7) ((err _) 0))",
            "7",
        ),
        (
            "(match (line (point 1 2) (point 3 4)) ((line (point _ b) (point c _)) (list b c)))",
            "(2 3)",
        ),
        (
            "(match (line (point 1 2) (point 3 4)) ((line _ (point _ d)) d))",
            "4",
        ),
        ("(let (_ 5) (match (ok 1) ((ok _) _)))", "5"),
        // a lambda in the arm, or around the match, captures the outer one
        (
            "(let (_ 5) ((match (ok 1) ((ok _) (lambda (x) (+ x _)))) 1))",
            "6",
        ),
        (
            "(let (_ 5) ((lambda (r) (match r ((ok _) _))) (ok 1)))",
            "5",
        ),
    ];
    let mut defines = String::new();
    let mut exports = String::from(
        "(fn budget () s32 (begin (wisp-start) (global.set $wisp-steps 1000000) 0))\n",
    );
    for (i, (source, _)) in cases.iter().enumerate() {
        defines += &format!("(define c{i} (lambda () {source}))\n");
        exports += &format!("(export (fn t-{i} () string (begin (budget) (show (w--m--c{i})))))\n");
    }
    let module = |defines: &str| {
        format!(
            "(module m (provide c0) (record point (x s32) (y s32)) (record line (from point) (to point))\n{defines})"
        )
    };
    let dir = module_files("wildcards", &[("m.wisp", &module(&defines))]);
    let emit = || {
        wisp_compiler::emit_wisp_module(
            &dir.join("m.wisp"),
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
    };
    let mut pkg = Package::compile(&format!("{}\n{exports}", emit().unwrap()), "wildcards");
    for (i, (source, want)) in cases.iter().enumerate() {
        assert_eq!(
            pkg.call(&format!("t-{i}"), pack::abi::Value::Tuple(vec![])),
            pack::abi::Value::String((*want).into()),
            "{source}"
        );
    }
    // a name twice is still refused
    let twice = "(ok (line (point _ a) (point _ a)))";
    let text = module(&format!(
        "(define c0 (lambda () (match (ok 1) ({twice} 1))))"
    ));
    std::fs::write(dir.join("m.wisp"), text).unwrap();
    let error = emit().unwrap_err();
    let why = format!("duplicate binding in match: {twice}");
    assert!(error.contains(&why), "{error}");
    std::fs::remove_dir_all(&dir).unwrap();
}

/// Forms of everything the reader accepts, for `compiled_wisp_is_read_as_the_session_reads_it`.
const READS: &[&str] = &[
    // quotes (t-0e8a9b)
    "'x",
    "'(\"p\" b)",
    "('a '(b 'c) ' d a'b)",
    "(`(a ,b ,@c) , d)",
    "(#'x #`(a #,b #,@c))",
    // strings, and every escape
    r#"("" "a;b(c" "\n\t\r\e\0\"\\" "\x41\x00\x1b\x7f" "é — ü")"#,
    r#"("\xff" "caf\xe9 \x80\x81é" "\xc3\xa9")"#,
    "(\"two\nlines\" a\"b\"c)",
    r###"(#"a "q" \n"# ##"b "# c"## #"d"#e)"###,
    // numbers, and what only looks like one
    "(1 -2 +3 007 5s64 -5s64 5u8 6u16 7u32 8u64)",
    "(1.5 -.5 2. 1e3f64 1.5f32 0.1f32 0.1 -0.0 1.0e999 1e-400f64 inff64 -inff32 nanf64)",
    "(- + ... -> a1 inf nan)",
    // the names of true and false, and every other #
    "(#t #f true false #a ## #<b>)",
    // comments and space
    "(a ; b ) \"\n c;d\n\t\r\n e)",
    "()",
    // types
    "(list<s32> fn<a b -> list<c>> (< a b) (fn id<T> (x) T x))",
];

/// Text the reader refuses, inside a form of a module.
const REFUSED: &[&str] = &[
    // strings (t-102057)
    r#""a\qb""#,
    r#""\xg1""#,
    r#""\x4""#,
    "\"abc",
    "\"abc\\",
    "#\"abc",
    "##\"abc\"#",
    // brackets and quotes
    "(a",
    "a)))",
    "'",
    "list<a",
    "list<a, b>",
    // numbers
    "1x",
    "1+",
    "1.2.3",
    "300u8",
    "5s32",
    "99999999999999999999",
];

/// Compiled Wisp and a session read source the same way (t-d6e518): the same data from what
/// the reader accepts, and the same error in the same place for what it refuses.
#[test]
fn compiled_wisp_is_read_as_the_session_reads_it() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let base = root.join(format!("target/wisp-reads/{}", std::process::id()));
    std::fs::create_dir_all(&base).unwrap();
    let evaluator = compile_big(
        &root.join("../interpreter/evaluator.wisp"),
        &base.join("evaluator"),
    );
    let mut session = wisp_compiler::interpreter::Interpreter::load(evaluator).unwrap();
    let emit = |text: &str| {
        let file = base.join("m.wisp");
        std::fs::write(&file, text).unwrap();
        wisp_compiler::emit_wisp_module(
            &file,
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
    };
    let mut different = Vec::new();

    let mut exports = String::from(
        "(fn budget () s32 (begin (wisp-start) (global.set $wisp-steps 1000000) 0))\n",
    );
    let mut defines = String::new();
    for (i, form) in READS.iter().enumerate() {
        defines.push_str(&format!("(define f{i} (lambda () (quote {form})))\n"));
        exports.push_str(&format!(
            "(export (fn t{i} () string (begin (budget) (utf8-safe (show (w--m--f{i}))))))\n"
        ));
    }
    match emit(&format!("(module m (provide f0)\n{defines})")) {
        Ok(source) => {
            let mut pkg = Package::compile(&format!("{source}\n{exports}"), "reads");
            for (i, form) in READS.iter().enumerate() {
                let compiled = pkg.call_granite(&format!("t{i}"), pack::abi::Value::Tuple(vec![]));
                let interpreted = session.evaluate(&format!("(quote {form})")).unwrap();
                if compiled != pack::abi::Value::String(interpreted.clone()) {
                    different.push(format!("{form}\n  {interpreted}\n  {compiled:?}"));
                }
            }
        }
        Err(error) => different.push(format!("the forms aren't read: {error}")),
    }

    for bad in REFUSED {
        let text = format!("(module m (provide f)\n  (define f (lambda () (quote {bad}))))");
        let interpreted = session.evaluate(&text).unwrap();
        // "error: line L, column C: why"
        let (place, why) = interpreted
            .strip_prefix("error: line ")
            .and_then(|rest| rest.split_once(": "))
            .unwrap_or_else(|| panic!("{bad}: {interpreted}"));
        let place = format!("m.wisp:{}\n", place.replace(", column ", ":"));
        match emit(&text) {
            Ok(_) => different.push(format!("{bad}\n  {interpreted}\n  accepted")),
            Err(error) if error.contains(why) && error.contains(&place) => {}
            Err(error) => different.push(format!("{bad}\n  {interpreted}\n  {error}")),
        }
    }
    // The session counts a column's bytes; the compiler, which shows the line, its characters.
    let error = emit("(module é \"\\q\")").unwrap_err();
    assert!(error.contains("m.wisp:1:12\n"), "{error}");
    std::fs::remove_dir_all(&base).unwrap();
    assert!(different.is_empty(), "{}", different.join("\n"));
}

/// What a compiled function answers with a quote in it is what the session answers (t-0e8a9b),
/// and quasiquote, which isn't in the subset yet, is refused by name.
#[test]
fn compiled_quotes_are_quotes() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = module_files(
        "quotes",
        &[
            (
                "quotes.wisp",
                "(module quotes (provide f g)
                   (define f (lambda () '(\"p\" b)))
                   (define g (lambda (x) (if (equal? x 'b) (list 'yes x) 'no))))",
            ),
            (
                "quasi.wisp",
                "(module quasi (provide f) (define f (lambda (x) `(a ,x))))",
            ),
        ],
    );
    let emit = |file: &str| {
        wisp_compiler::emit_wisp_module(
            &dir.join(file),
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
    };
    let quotes = emit("quotes.wisp");
    let quasi = emit("quasi.wisp");
    std::fs::remove_dir_all(&dir).unwrap();
    let exports = r#"
(fn shown ((v value)) string (show v))
(fn budget () s32 (begin (wisp-start) (global.set $wisp-steps 1000000) 0))
(export (fn t-f () string (begin (budget) (shown (w--quotes--f)))))
(export (fn t-g () string (begin (budget) (shown (w--quotes--g (symbol "b"))))))
"#;
    let mut pkg = Package::compile(&format!("{}\n{exports}", quotes.unwrap()), "quotes");
    for (f, want) in [("t-f", "(\"p\" b)"), ("t-g", "(yes b)")] {
        assert_eq!(
            pkg.call_granite(f, pack::abi::Value::Tuple(vec![])),
            pack::abi::Value::String(want.into()),
            "{f}"
        );
    }
    let error = quasi.unwrap_err();
    assert!(
        error.contains("quasiquote isn't in the compiled subset"),
        "{error}"
    );
}

/// A name nothing defines is refused as the module is compiled, in the words a session uses
/// when it evaluates one (t-75562378f186), wherever it is and whether or not it would run.
/// What a session has and compiled Wisp doesn't is refused too, but isn't called unbound.
#[test]
fn unknown_names_are_refused_compiled() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let base = root.join(format!("target/wisp-unbound/{}", std::process::id()));
    std::fs::create_dir_all(&base).unwrap();
    let evaluator = compile_big(
        &root.join("../interpreter/evaluator.wisp"),
        &base.join("evaluator"),
    );
    let mut session = wisp_compiler::interpreter::Interpreter::load(evaluator).unwrap();
    let emit = |defines: &str| {
        let file = base.join("m.wisp");
        std::fs::write(&file, format!("(module m (provide c0) {defines})")).unwrap();
        wisp_compiler::emit_wisp_module(
            &file,
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
    };
    let mut different = Vec::new();

    // each an expression that evaluates the name, so a session answers with the same error
    for source in [
        "foo",
        "(foo 1)",
        "(list 1 foo)",
        "(match (ok 1) ((ok _) _))",
        "(let ((a 1) (b a)) b)",
        "((lambda (x) (+ x y)) 1)",
        "(if true foo 1)",
        // a special form's name is no value
        "(list if)",
        // with what to write instead
        "(map car (list))",
        "(print 1)",
        "(set! x 1)",
        "(first (list 1))",
    ] {
        let interpreted = session.evaluate(source).unwrap();
        let why = interpreted.strip_prefix("error: ").unwrap_or(&interpreted);
        // which function it was in, the compiler says its own way
        let why = why.split(" (in ").next().unwrap();
        assert!(why.starts_with("unbound symbol: "), "{source}: {why}");
        for define in [
            format!("(define c0 (lambda () {source}))"),
            format!("(define c0 {source})"),
        ] {
            match emit(&define).err() {
                Some(error) if error == format!("m.c0: {why}") => {}
                other => different.push(format!("{define}\n  {why}\n  {other:?}")),
            }
        }
    }
    // a branch that wouldn't run
    let error = emit("(define c0 (lambda () (if true 1 foo)))").err();
    if error.as_deref() != Some("m.c0: unbound symbol: foo") {
        different.push(format!("a branch that wouldn't run\n  {error:?}"));
    }

    for (source, what) in [
        ("(tcp-listen \"127.0.0.1:0\")", "tcp-listen"),
        ("(list self)", "self"),
        ("(some 1)", "some"),
        ("(fn f () s32 1)", "fn"),
        ("(1 : s64)", "(1 : s64)"),
    ] {
        let error = emit(&format!("(define c0 (lambda () {source}))")).err();
        let want = format!("m.c0: {what} isn't in the compiled subset");
        if error.as_ref() != Some(&want) {
            different.push(format!("{source}\n  {want}\n  {error:?}"));
        }
    }

    // every kind of builtin is still one, as a value and called
    for name in [
        "+",
        "list",
        "car",
        "error-text",
        "tuple",
        "list-get",
        "string-len",
        "string->s32",
        "utf8-length",
        "hex?",
        "equal?",
        "hash-map",
        "vector-push!",
        "s64",
        "i32.add",
        "i64.extend_i32_s",
        "f64.add",
        "now",
        "sha256",
        "fs-read",
        "dir-entry",
        "dir-entry.name",
    ] {
        for source in [format!("(list {name})"), format!("({name} 1)")] {
            if let Err(error) = emit(&format!("(define c0 (lambda () {source}))")) {
                different.push(format!("{source}\n  a builtin\n  {error}"));
            }
        }
    }

    // nil is a value the session has a name for
    let nil = session.evaluate("(list nil 1)").unwrap();
    let exports = "(export (fn t () string (begin (wisp-start) (global.set $wisp-steps 1000) (show (w--m--c0)))))";
    let source = emit("(define c0 (lambda () (list nil 1)))").unwrap();
    let mut pkg = Package::compile(&format!("{source}\n{exports}"), "nil");
    let compiled = pkg.call("t", pack::abi::Value::Tuple(vec![]));
    if compiled != pack::abi::Value::String(nil.clone()) {
        different.push(format!("(list nil 1)\n  {nil}\n  {compiled:?}"));
    }
    std::fs::remove_dir_all(&base).unwrap();
    assert!(different.is_empty(), "{}", different.join("\n"));
}

#[test]
fn macro_introduced_definitions_are_private() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = std::env::temp_dir().join(format!("wisp_private_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("private.wisp");
    let emit = |own: &str| {
        std::fs::write(
            &path,
            format!(
                "(module private (provide (contract-out (f (-> s32 s32))))
          (define-syntax def7 (syntax-rules () ((_) (define hidden 7))))
          (def7) {own} (define (f x) (+ x hidden)))"
            ),
        )
        .unwrap();
        wisp_compiler::emit_wisp_module(
            &path,
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
    };
    assert!(
        emit("")
            .expect_err("hidden must be unbound")
            .to_string()
            .contains("hidden")
    );
    let source = emit("(define hidden 100)").unwrap();
    let mut pkg = Package::compile(&source, "private");
    use pack::abi::Value;
    match pkg.call(
        "wisp:module/private.wisp-pkg--private--f",
        Value::Tuple(vec![Value::S32(1_000_000), Value::S32(20)]),
    ) {
        Value::Result { value: Ok(x), .. } => assert_eq!(*x, Value::S32(120)),
        other => panic!("{other:?}"),
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn resolved_records_across_frontends() {
    use pack::abi::Value;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join(format!("target/resolved-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let a = r#"(module a (provide box mk read build pts)
        (record pt (x s32)) (record box (p pt))
        (define (mk n) (pt n))
        (define (read b) (pt.x (box.p b)))
        (define-syntax pts (syntax-rules () ((_) (list-new pt))))
        (define-syntax build (syntax-rules ()
          ((_ g) (begin (record generated (x s32))
                        (define (g v)
                          (if (= v 0) (generated.x v)
                            (if (= v 1) (list-len (list-push (list-new generated) v))
                              (match (generated (generated.x (generated v))) ((generated q) q))))))))))"#;
    let m = r#"(module m (provide (contract-out (good (-> s32 s32)) (bad (-> s32 s32))
        (generated-f (-> s32 s32)) (second-f (-> s32 s32)) (make-box (-> s32 b/box)) (count (-> s32 s32))))
        (require (prefix-in b/ a) "./a.wisp")
        (record pt (z s32)) (define point pt) (record alias-holder (item point)) (record holder (p b/box))
        (record generated (local s32)) (b/build generated-f) (b/build second-f)
        (define (make-box n) (b/box (b/mk n)))
        (define (good n) (b/read (holder.p (holder (make-box n)))))
        (define (bad n) (b/read (b/box (alias-holder.item (alias-holder (pt n))))))
        (define (count n) (list-len (list-push (b/pts) (b/mk n)))))"#;
    std::fs::write(dir.join("a.wisp"), a).unwrap();
    std::fs::write(dir.join("m.wisp"), m).unwrap();
    let mut session = wisp_compiler::interpreter::Interpreter::load(compile_big(
        &root.join("../interpreter/evaluator.wisp"),
        &dir.join("session"),
    ))
    .unwrap();
    let result = session.evaluate(&format!("{a} {m} (require m)")).unwrap();
    assert_eq!(result, "()");
    let package = wisp_compiler::wisp_package(
        &dir.join("m.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
        &[],
    )
    .unwrap();
    let mut pkg = Package::compile(&package.source, "m");
    match pkg.call(
        "wisp:module/m.wisp-pkg--m--make-box",
        Value::Tuple(vec![Value::S32(1_000_000), Value::S32(20)]),
    ) {
        Value::Result { value: Ok(v), .. } => {
            assert!(matches!(*v, Value::Record { ref type_name, .. } if type_name == "wr--a--box"))
        }
        other => panic!("{other:?}"),
    }
    // Exercise actor registration with both load orders. The local test host
    // cannot start a Theater package, so stub just that call.
    let actor = dir.join("actor");
    std::fs::create_dir_all(&actor).unwrap();
    for file in std::fs::read_dir(root.join("../interpreter")).unwrap() {
        let file = file.unwrap();
        if file.path().extension().is_some_and(|ext| ext == "wisp") {
            std::fs::copy(file.path(), actor.join(file.file_name())).unwrap();
        }
    }
    std::fs::write(
        actor.join("compiled.wisp"),
        wisp_compiler::compiled_wisp_file(&[package]).replace("(wisp-start--m)", "(nil)"),
    )
    .unwrap();
    let image = wisp_compiler::interpreter::InterpreterImage::load(compile_big(
        &actor.join("evaluator.wisp"),
        &dir.join("bundled"),
    ))
    .unwrap();
    for setup in [format!("(require m) {a}"), format!("{a} (require m)")] {
        let mut actor_session = image.session().unwrap();
        let actual = actor_session
            .evaluate(&format!(
                "(record pt (local s32)) {setup} (require a) (read (box (mk 13)))"
            ))
            .unwrap();
        assert_eq!(actual, "13");
        assert!(
            actor_session
                .evaluate("(box (pt 1))")
                .unwrap()
                .contains("expected pt")
        );
    }
    for (arg, expected) in [(0, "expected record generated"), (1, "expected generated")] {
        let diagnostic = session.evaluate(&format!("(generated-f {arg})")).unwrap();
        assert!(diagnostic.contains(expected), "{diagnostic}");
        match pkg.call(
            "wisp:module/m.wisp-pkg--m--generated-f",
            Value::Tuple(vec![Value::S32(1_000_000), Value::S32(arg)]),
        ) {
            Value::Result { value: Err(v), .. } => {
                assert!(format!("{v:?}").contains(expected), "{v:?}")
            }
            other => panic!("{other:?}"),
        }
    }
    let mut call = |name: &str| {
        pkg.call(
            &format!("wisp:module/m.wisp-pkg--m--{name}"),
            Value::Tuple(vec![Value::S32(1_000_000), Value::S32(20)]),
        )
    };
    for (name, expected) in [
        ("good", 20),
        ("generated-f", 20),
        ("second-f", 20),
        ("count", 1),
    ] {
        assert_eq!(
            session.evaluate(&format!("({name} 20)")).unwrap(),
            expected.to_string()
        );
        match call(name) {
            Value::Result { value: Ok(v), .. } => assert_eq!(*v, Value::S32(expected)),
            other => panic!("{name}: {other:?}"),
        }
    }
    assert!(
        session
            .evaluate("(bad 20)")
            .unwrap()
            .contains("expected pt")
    );
    match call("bad") {
        Value::Result { value: Err(v), .. } => {
            assert!(format!("{v:?}").contains("expected pt"), "{v:?}")
        }
        other => panic!("{other:?}"),
    }
    std::fs::remove_dir_all(&dir).unwrap();
}

#[test]
fn record_visibility_and_ambiguity_agree() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let a = "(module a (provide pt) (record pt (x s32)) (record secret (s s32)))";
    let b = "(module b (provide pt) (record pt (y s32)))";
    let dir = module_files("record_visibility", &[("a.wisp", a), ("b.wisp", b)]);
    let mut session = wisp_compiler::interpreter::Interpreter::load(compile_big(
        &root.join("../interpreter/evaluator.wisp"),
        &dir.join("session"),
    ))
    .unwrap();
    assert_eq!(session.evaluate(&format!("{a} {b}")).unwrap(), "()");
    let ambiguous = &["ambiguous", "a/pt", "b/pt"][..];
    for (index, body) in [
        "(fn f ((p pt)) s32 0)",
        "(fn f () pt 0)",
        "(variant choice (pick pt))",
    ]
    .iter()
    .enumerate()
    {
        let msg = session
            .evaluate(&format!(
                "(module diag{index} (require (prefix-in a/ a)) (require (prefix-in b/ b)) {body})"
            ))
            .unwrap();
        assert!(ambiguous.iter().all(|n| msg.contains(n)), "{msg}");
    }
    let local = "(module local (provide point) (record pt (x s32)) (define point pt))";
    let imported = r#"(module imported (provide point) (require a "./a.wisp") (define point pt))"#;
    for (provider, source) in [("local", local), ("imported", imported)] {
        let client = format!(
            r#"(module via-{provider} (provide (contract-out (f (-> s32 s32))))
            (require {provider} "./{provider}.wisp") (record h (p point))
            (define (f n) (match (h (point n)) ((h (pt x)) x))))"#
        );
        std::fs::write(dir.join(format!("{provider}.wisp")), source).unwrap();
        let path = dir.join(format!("via-{provider}.wisp"));
        std::fs::write(&path, &client).unwrap();
        assert_eq!(session.evaluate(&format!("{source} {client} (require (prefix-in {provider}/ via-{provider})) ({provider}/f 9)")).unwrap(),"9");
        let generated = wisp_compiler::emit_wisp_module(
            &path,
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
        .unwrap();
        let mut pkg = Package::compile(&generated, &format!("via-{provider}"));
        use pack::abi::Value;
        match pkg.call(
            &format!("wisp:module/via-{provider}.wisp-pkg--via-{provider}--f"),
            Value::Tuple(vec![Value::S32(1_000_000), Value::S32(9)]),
        ) {
            Value::Result { value: Ok(v), .. } => assert_eq!(*v, Value::S32(9)),
            other => panic!("{other:?}"),
        }
    }
    for (client, body, expected) in [
        ("hidden", "(record h (p secret))", &["secret"][..]),
        (
            "too-early",
            "(record h (p point)) (define point a/pt)",
            &["point"][..],
        ),
        ("collision", "(record h (p pt))", ambiguous),
        ("nested", "(record h (p (list pt)))", ambiguous),
        ("element", "(define empty (list-new pt))", ambiguous),
        (
            "boundary",
            "(provide (contract-out (f (-> s32 (list pt))))) (define (f n) (list))",
            ambiguous,
        ),
    ] {
        let source = format!(
            r#"(module {client} (require (prefix-in a/ a) "./a.wisp")
            (require (prefix-in b/ b) "./b.wisp") {body})"#
        );
        let path = dir.join(format!("{client}.wisp"));
        std::fs::write(&path, &source).unwrap();
        let interpreted = session.evaluate(&source).unwrap();
        assert!(interpreted.starts_with("error:"), "{source}: {interpreted}");
        let compiled = wisp_compiler::emit_wisp_module(
            &path,
            &[root.join("..")],
            &root.join("../interpreter/runtime.wisp"),
        )
        .unwrap_err();
        for needle in expected {
            assert!(interpreted.contains(needle), "{interpreted}");
            assert!(compiled.contains(needle), "{compiled}");
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}
