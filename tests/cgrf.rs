use std::path::PathBuf;
use std::process::Command;
use std::sync::OnceLock;

use granite::compiler::{self, EmitOptions};
use pack::abi::{Value, ValueType};
use wasmtime::{Config, Engine, Instance, Memory, Module, Store};

fn package() -> &'static PathBuf {
    static PACKAGE: OnceLock<PathBuf> = OnceLock::new();
    PACKAGE.get_or_init(|| {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        let out = root.join(format!("target/cgrf-tests/{}/values", std::process::id()));
        compiler::compile(
            &root.join("tests/fixtures/cgrf_v3.wisp"),
            &out,
            EmitOptions::default(),
        )
        .unwrap()
        .wasm
    })
}

struct Guest {
    store: Store<()>,
    instance: Instance,
    memory: Memory,
}

impl Guest {
    fn new() -> Self {
        let mut config = Config::new();
        config.wasm_tail_call(true);
        let engine = Engine::new(&config).unwrap();
        let module = Module::from_file(&engine, package()).unwrap();
        let mut store = Store::new(&engine, ());
        let instance = Instance::new(&mut store, &module, &[]).unwrap();
        let memory = instance.get_memory(&mut store, "memory").unwrap();
        Self {
            store,
            instance,
            memory,
        }
    }

    fn alloc(&mut self, size: i32) -> i32 {
        self.instance
            .get_typed_func::<i32, i32>(&mut self.store, "__pack_alloc")
            .unwrap()
            .call(&mut self.store, size)
            .unwrap()
    }

    fn read_output(&self, slots: i32) -> Vec<u8> {
        let mut ptr_len = [0u8; 8];
        self.memory
            .read(&self.store, slots as usize, &mut ptr_len)
            .unwrap();
        let ptr = u32::from_le_bytes(ptr_len[..4].try_into().unwrap()) as usize;
        let len = u32::from_le_bytes(ptr_len[4..].try_into().unwrap()) as usize;
        let mut bytes = vec![0; len];
        self.memory.read(&self.store, ptr, &mut bytes).unwrap();
        assert_v3(&bytes);
        bytes
    }

    fn call(&mut self, name: &str, input: Value) -> Value {
        let input = pack::encode(&input).unwrap();
        assert_v3(&input);
        let ptr = self.alloc(input.len() as i32);
        let slots = self.alloc(8);
        self.memory
            .write(&mut self.store, ptr as usize, &input)
            .unwrap();
        let status = self
            .instance
            .get_typed_func::<(i32, i32, i32, i32), i32>(&mut self.store, name)
            .unwrap()
            .call(&mut self.store, (ptr, input.len() as i32, slots, slots + 4))
            .unwrap();
        assert_eq!(status, 0);
        pack::decode(&self.read_output(slots)).unwrap()
    }
}

fn assert_v3(bytes: &[u8]) {
    assert_eq!(&bytes[..4], b"CGRF");
    assert_eq!(u16::from_le_bytes(bytes[4..6].try_into().unwrap()), 3);
}

#[test]
fn test_cgrf_metadata_uses_v3() {
    let mut guest = Guest::new();
    let slots = guest.alloc(8);
    let status = guest
        .instance
        .get_typed_func::<(i32, i32), i32>(&mut guest.store, "__pack_types")
        .unwrap()
        .call(&mut guest.store, (slots, slots + 4))
        .unwrap();
    assert_eq!(status, 0);
    let metadata = pack::decode_metadata_with_hashes(&guest.read_output(slots)).unwrap();
    assert!(
        metadata
            .export_hashes
            .iter()
            .any(|interface| interface.name == "exports")
    );
}

#[test]
fn test_cgrf_scalar_string_and_list_roundtrips() {
    let mut guest = Guest::new();
    assert_eq!(guest.call("answer", Value::Tuple(vec![])), Value::S32(42));
    assert_eq!(
        guest.call("identity64", Value::S64(i64::MAX)),
        Value::S64(i64::MAX)
    );
    assert_eq!(
        guest.call("add", Value::Tuple(vec![Value::S32(17), Value::S32(25)])),
        Value::S32(42)
    );
    for text in ["", "hello, λ 🌍"] {
        let input = Value::String(text.into());
        assert_eq!(guest.call("echo", input.clone()), input);
    }
    for items in [vec![], vec![Value::S32(-1), Value::S32(42)]] {
        let input = Value::List {
            elem_type: ValueType::S32,
            items,
        };
        assert_eq!(guest.call("list-id", input.clone()), input);
    }
}

#[test]
fn test_cgrf_primitive_array_widths() {
    let mut guest = Guest::new();
    for (name, elem_type, items) in [
        (
            "bytes-id",
            ValueType::U8,
            vec![Value::U8(0), Value::U8(255), Value::U8(17)],
        ),
        (
            "list64-id",
            ValueType::S64,
            vec![Value::S64(i64::MIN), Value::S64(i64::MAX)],
        ),
        (
            "floats-id",
            ValueType::F32,
            vec![Value::F32(-1.25), Value::F32(3.5)],
        ),
        (
            "doubles-id",
            ValueType::F64,
            vec![Value::F64(-1.25), Value::F64(3.5)],
        ),
    ] {
        for items in [vec![], items] {
            let input = Value::List {
                elem_type: elem_type.clone(),
                items,
            };
            assert_eq!(guest.call(name, input.clone()), input, "{name}");
        }
    }
}

#[test]
fn test_cgrf_lists_of_strings_and_arrays() {
    let mut guest = Guest::new();
    let tuple = Value::Tuple(vec![
        Value::String("λ".into()),
        Value::List {
            elem_type: ValueType::U8,
            items: vec![Value::U8(255), Value::U8(42)],
        },
    ]);
    assert_eq!(guest.call("tuple-id", tuple.clone()), tuple);
    let strings = Value::List {
        elem_type: ValueType::String,
        items: vec![Value::String("λ".into()), Value::String("".into())],
    };
    assert_eq!(guest.call("strings-id", strings.clone()), strings);
    let nested = Value::List {
        elem_type: ValueType::List(Box::new(ValueType::S32)),
        items: vec![
            Value::List {
                elem_type: ValueType::S32,
                items: vec![Value::S32(42), Value::S32(-1)],
            },
            Value::List {
                elem_type: ValueType::S32,
                items: vec![],
            },
        ],
    };
    assert_eq!(guest.call("nested-id", nested.clone()), nested);
}

#[test]
fn test_cgrf_option_and_result_values() {
    let mut guest = Guest::new();
    for (name, value) in [
        ("some-value", Some(Box::new(Value::S32(42)))),
        ("none-value", None),
    ] {
        assert_eq!(
            guest.call(name, Value::Tuple(vec![])),
            Value::Option {
                inner_type: ValueType::S32,
                value
            }
        );
    }
    for (name, value) in [
        ("ok-value", Ok(Box::new(Value::S32(42)))),
        ("err-value", Err(Box::new(Value::S32(-1)))),
    ] {
        assert_eq!(
            guest.call(name, Value::Tuple(vec![])),
            Value::Result {
                ok_type: ValueType::S32,
                err_type: ValueType::S32,
                value
            }
        );
    }
}

#[test]
fn test_cgrf_pack_runtime_roundtrip() {
    let runtime = pack::Runtime::new();
    let bytes = std::fs::read(package()).unwrap();
    let module = runtime.load_module(&bytes).unwrap();
    let mut instance = module.instantiate().unwrap();
    assert_eq!(
        instance
            .call_with_value("answer", &Value::Tuple(vec![]))
            .unwrap(),
        Value::S32(42)
    );
}

#[test]
fn test_cgrf_cli_and_dependency_bridge() {
    let cli = env!("CARGO_BIN_EXE_granite");
    let output = Command::new(cli)
        .arg("run-module")
        .arg(package())
        .arg("answer")
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(String::from_utf8(output.stdout).unwrap().trim(), "42");

    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let imported = compiler::compile(
        &root.join("tests/fixtures/cgrf_v3_import.wisp"),
        &package().parent().unwrap().join("imported"),
        EmitOptions::default(),
    )
    .unwrap();
    let output = Command::new(cli)
        .arg("run-module")
        .arg(&imported.wasm)
        .arg("imported-echo")
        .args(["--input", "hello, λ 🌍", "--dep"])
        .arg(format!("values={}", package().display()))
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(
        String::from_utf8(output.stdout).unwrap().trim(),
        "hello, λ 🌍"
    );

    let output = Command::new(cli)
        .arg("run-module")
        .arg(&imported.wasm)
        .arg("imported-list")
        .arg("--dep")
        .arg(format!("values={}", package().display()))
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(String::from_utf8(output.stdout).unwrap().trim(), "42");

    let output = Command::new(cli)
        .arg("run-module")
        .arg(&imported.wasm)
        .arg("imported-tuple")
        .arg("--dep")
        .arg(format!("values={}", package().display()))
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let result = String::from_utf8(output.stdout).unwrap();
    assert!(result.contains("λ") && result.contains("U8"), "{result}");
}

#[test]
fn test_cgrf_any_scalar_roundtrips() {
    let mut guest = Guest::new();
    // A top-level dynamic `any` must survive the guest boundary unchanged for
    // each scalar node kind: decode copies the input CGRF into a len-prefixed
    // blob, and encode copies it straight back out.
    for value in [
        Value::S32(42),
        Value::S32(-1),
        Value::S64(i64::MIN),
        Value::Bool(true),
        Value::U32(7),
        Value::String("hello, λ".into()),
    ] {
        assert_eq!(
            guest.call("roundtrip", value.clone()),
            value,
            "roundtrip {value:?}"
        );
    }
}

#[test]
fn test_cgrf_any_inspect_and_construct() {
    let mut guest = Guest::new();
    // any-as-s32 reads the scalar out of the incoming CGRF value; any-s32 builds
    // a fresh CGRF S32 node that the boundary encodes back to the host.
    assert_eq!(guest.call("any-inc", Value::S32(41)), Value::S32(42));
    assert_eq!(guest.call("any-inc", Value::S32(-1)), Value::S32(0));
}

#[test]
fn test_cgrf_any_string_inspect_and_construct() {
    let mut guest = Guest::new();
    // any-as-string views the CGRF string payload in place (zero-copy), and
    // any-string builds a fresh CGRF String node the boundary encodes out.
    for (input, want) in [("hi", "hi!"), ("", "!"), ("héllo λ", "héllo λ!")] {
        assert_eq!(
            guest.call("any-shout", Value::String(input.into())),
            Value::String(want.into()),
        );
    }
}

#[test]
fn test_cgrf_any_echo_wisp_codec() {
    let mut guest = Guest::new();
    // any-echo copies the whole CGRF blob in pure Wisp using only the byte-view
    // primitives (any-addr / heap-alloc / any-from-addr). Every value kind must
    // survive — proving the marshal/unmarshal codec needs no per-type support.
    let item = Value::Record {
        type_name: "todo-item".into(),
        fields: vec![
            ("id".into(), Value::U32(1)),
            ("title".into(), Value::String("ship it".into())),
            ("done".into(), Value::Bool(false)),
        ],
    };
    for value in [
        Value::S32(42),
        Value::Bool(true),
        Value::String("héllo λ".into()),
        Value::List {
            elem_type: ValueType::S32,
            items: vec![Value::S32(1), Value::S32(2), Value::S32(3)],
        },
        item,
    ] {
        assert_eq!(
            guest.call("any-echo", value.clone()),
            value,
            "echo {value:?}"
        );
    }
}

/// An import's arguments when every one is an s32 encode as Pack encodes the tuple: the
/// tuple node holds its element count before the child indices. Without the count a
/// validating callee (#184), or Pack itself, refuses the call, as a compiled Wisp
/// module's exports did when the actor called them (M2).
#[test]
fn an_import_with_several_s32_arguments_encodes_as_pack_does() {
    use wasmtime::{Caller, Linker};
    let src = r#"
(import probe f ((a s32) (b s32)) (result s32 string))
(export (fn go () s32 (match (f 7 9) ((ok x) x) ((err e) -1))))
"#;
    let dir = std::env::temp_dir().join(format!("cgrf_s32_args_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("program.wisp");
    std::fs::write(&file, src).unwrap();
    let wasm = compiler::compile(&file, &dir.join("program"), EmitOptions::default())
        .expect("compile")
        .wasm;
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::new(&engine, std::fs::read(wasm).unwrap()).unwrap();
    let sent = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
    let mut store = Store::new(&engine, ());
    let mut linker = Linker::new(&engine);
    let keep = sent.clone();
    linker
        .func_wrap(
            "probe",
            "f",
            move |mut c: Caller<'_, ()>, p: i32, l: i32, _out: i32, _out_len: i32| -> i32 {
                let memory = c.get_export("memory").unwrap().into_memory().unwrap();
                let mut bytes = vec![0; l as usize];
                memory.read(&c, p as usize, &mut bytes).unwrap();
                *keep.lock().unwrap() = bytes;
                -1
            },
        )
        .unwrap();
    let instance = linker.instantiate(&mut store, &module).unwrap();
    let go = instance
        .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, "go")
        .unwrap();
    // the call fails (the probe answers -1); only what it sent matters here
    let _ = go.call(&mut store, (0, 0, 0, 0));
    let bytes = sent.lock().unwrap().clone();
    assert_eq!(
        bytes,
        pack::encode(&Value::Tuple(vec![Value::S32(7), Value::S32(9)])).unwrap()
    );
}

/// An import answering a record decodes its fields: alone, inside a result, and inside a
/// result inside a result (what a compiled Wisp module's (result event string) export
/// answers its actor, M2). The record carries a list and an s32 beside its strings.
#[test]
fn an_import_answering_a_record_decodes_its_fields() {
    use wasmtime::{Caller, Linker};
    let src = r#"
(record r0 (a string) (xs (list string)) (n s32) (b string))
(record outer (tag string) (inner r0) (rs (list r0)))
(import probe bare () r0)
(import probe nested () (result outer string))
(import probe one () (result r0 string))
(import probe two () (result (result r0 string) string))
(fn show ((x r0)) string
  (string-append (r0.a x) (string-append (list-get (r0.xs x) 1) (r0.b x))))
(export (fn t-bare () string (show (bare))))
(export (fn t-one () string (match (one) ((ok x) (show x)) ((err e) e))))
(export (fn t-two () string
  (match (two) ((ok r) (match r ((ok x) (show x)) ((err e) e))) ((err e) e))))
(export (fn t-n () s32 (r0.n (bare))))
(export (fn t-nested () string
  (match (nested)
    ((ok o) (string-append (outer.tag o)
      (string-append (show (outer.inner o))
        (string-append (show (list-get (outer.rs o) 0)) (show (list-get (outer.rs o) 1))))))
    ((err e) e))))
"#;
    let dir = std::env::temp_dir().join(format!("cgrf_record_import_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("program.wisp");
    std::fs::write(&file, src).unwrap();
    let wasm = compiler::compile(&file, &dir.join("program"), EmitOptions::default())
        .expect("compile")
        .wasm;
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::new(&engine, std::fs::read(wasm).unwrap()).unwrap();
    let rec = Value::Record {
        type_name: "r0".into(),
        fields: vec![
            ("a".into(), Value::String("A".into())),
            (
                "xs".into(),
                Value::List {
                    elem_type: ValueType::String,
                    items: vec![Value::String("x".into()), Value::String("-".into())],
                },
            ),
            ("n".into(), Value::S32(-7)),
            ("b".into(), Value::String("B".into())),
        ],
    };
    let rt = ValueType::Record("r0".into());
    let other = |a: &str, n: i32| Value::Record {
        type_name: "r0".into(),
        fields: vec![
            ("a".into(), Value::String(a.into())),
            (
                "xs".into(),
                Value::List {
                    elem_type: ValueType::String,
                    items: vec![Value::String("x".into()), Value::String(":".into())],
                },
            ),
            ("n".into(), Value::S32(n)),
            ("b".into(), Value::String(";".into())),
        ],
    };
    let nested = Value::Result {
        ok_type: ValueType::Record("outer".into()),
        err_type: ValueType::String,
        value: Ok(Box::new(Value::Record {
            type_name: "outer".into(),
            fields: vec![
                ("tag".into(), Value::String("T".into())),
                ("inner".into(), rec.clone()),
                (
                    "rs".into(),
                    Value::List {
                        elem_type: rt.clone(),
                        items: vec![other("P", 1), other("Q", 2)],
                    },
                ),
            ],
        })),
    };
    let one = Value::Result {
        ok_type: rt.clone(),
        err_type: ValueType::String,
        value: Ok(Box::new(rec.clone())),
    };
    let two = Value::Result {
        ok_type: ValueType::Result {
            ok: Box::new(rt),
            err: Box::new(ValueType::String),
        },
        err_type: ValueType::String,
        value: Ok(Box::new(one.clone())),
    };
    let mut linker = Linker::new(&engine);
    for (name, v) in [
        ("bare", rec),
        ("one", one),
        ("two", two),
        ("nested", nested),
    ] {
        let bytes = pack::encode(&v).unwrap();
        linker
            .func_wrap(
                "probe",
                name,
                move |mut c: Caller<'_, ()>, _p: i32, _l: i32, out: i32, out_len: i32| -> i32 {
                    let alloc = c
                        .get_export("__pack_alloc")
                        .unwrap()
                        .into_func()
                        .unwrap()
                        .typed::<i32, i32>(&c)
                        .unwrap();
                    let at = alloc.call(&mut c, bytes.len() as i32).unwrap();
                    let memory = c.get_export("memory").unwrap().into_memory().unwrap();
                    memory.write(&mut c, at as usize, &bytes).unwrap();
                    memory
                        .write(&mut c, out as usize, &at.to_le_bytes())
                        .unwrap();
                    memory
                        .write(
                            &mut c,
                            out_len as usize,
                            &(bytes.len() as i32).to_le_bytes(),
                        )
                        .unwrap();
                    1
                },
            )
            .unwrap();
    }
    let mut store = Store::new(&engine, ());
    let instance = linker.instantiate(&mut store, &module).unwrap();
    let memory = instance.get_memory(&mut store, "memory").unwrap();
    let mut call = |f: &str| {
        let alloc = instance
            .get_typed_func::<i32, i32>(&mut store, "__pack_alloc")
            .unwrap();
        let input = pack::encode(&Value::Tuple(vec![])).unwrap();
        let ptr = alloc.call(&mut store, input.len() as i32).unwrap();
        let slots = alloc.call(&mut store, 8).unwrap();
        memory.write(&mut store, ptr as usize, &input).unwrap();
        let status = instance
            .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, f)
            .unwrap()
            .call(&mut store, (ptr, input.len() as i32, slots, slots + 4))
            .unwrap();
        assert_eq!(status, 0, "{f}");
        let mut pl = [0u8; 8];
        memory.read(&store, slots as usize, &mut pl).unwrap();
        let p = u32::from_le_bytes(pl[..4].try_into().unwrap()) as usize;
        let l = u32::from_le_bytes(pl[4..].try_into().unwrap()) as usize;
        let mut out = vec![0; l];
        memory.read(&store, p, &mut out).unwrap();
        pack::decode(&out).unwrap()
    };
    for f in ["t-bare", "t-one", "t-two"] {
        assert_eq!(call(f), Value::String("A-B".into()), "{f}");
    }
    assert_eq!(call("t-n"), Value::S32(-7));
    // a record holding a record and a list of records: the save/restore path (ivo)
    assert_eq!(call("t-nested"), Value::String("TA-BP:;Q:;".into()));
}

/// 3ceba0ec: a 64-bit value an import answers inside a record, an option or a result keeps its
/// full width (the recursive decoder stored every field and payload as an i32, so the upper
/// half of an s64, u64 or f64 was lost).
#[test]
fn wide_values_in_records_options_and_results_keep_their_width() {
    use wasmtime::{Caller, Linker};
    let src = r#"
(record w (big s64) (f f64) (s string))
(import probe rec () w)
(import probe opt () (option s64))
(import probe res () (result s64 string))
(import probe res-err () (result string f64))
(export (fn t-big () s64 (w.big (rec))))
(export (fn t-f () f64 (w.f (rec))))
(export (fn t-s () string (w.s (rec))))
(export (fn t-opt () s64 (match (opt) ((some x) x) ((none) 0s64))))
(export (fn t-res () s64 (match (res) ((ok x) x) ((err e) 0s64))))
(export (fn t-res-err () f64 (match (res-err) ((ok s) 0.0) ((err x) x))))
"#;
    let dir = std::env::temp_dir().join(format!("cgrf_wide_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("program.wisp");
    std::fs::write(&file, src).unwrap();
    let wasm = compiler::compile(&file, &dir.join("program"), EmitOptions::default())
        .expect("compile")
        .wasm;
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::new(&engine, std::fs::read(wasm).unwrap()).unwrap();
    let big = 5_000_000_123i64;
    let f = 1.0e300f64;
    let answers = [
        (
            "rec",
            Value::Record {
                type_name: "w".into(),
                fields: vec![
                    ("big".into(), Value::S64(big)),
                    ("f".into(), Value::F64(f)),
                    ("s".into(), Value::String("text".into())),
                ],
            },
        ),
        (
            "opt",
            Value::Option {
                inner_type: ValueType::S64,
                value: Some(Box::new(Value::S64(big))),
            },
        ),
        (
            "res",
            Value::Result {
                ok_type: ValueType::S64,
                err_type: ValueType::String,
                value: Ok(Box::new(Value::S64(big))),
            },
        ),
        (
            "res-err",
            Value::Result {
                ok_type: ValueType::String,
                err_type: ValueType::F64,
                value: Err(Box::new(Value::F64(f))),
            },
        ),
    ];
    let mut linker = Linker::new(&engine);
    for (name, v) in answers {
        let bytes = pack::encode(&v).unwrap();
        linker
            .func_wrap(
                "probe",
                name,
                move |mut c: Caller<'_, ()>, _p: i32, _l: i32, out: i32, out_len: i32| -> i32 {
                    let alloc = c
                        .get_export("__pack_alloc")
                        .unwrap()
                        .into_func()
                        .unwrap()
                        .typed::<i32, i32>(&c)
                        .unwrap();
                    let at = alloc.call(&mut c, bytes.len() as i32).unwrap();
                    let memory = c.get_export("memory").unwrap().into_memory().unwrap();
                    memory.write(&mut c, at as usize, &bytes).unwrap();
                    memory
                        .write(&mut c, out as usize, &at.to_le_bytes())
                        .unwrap();
                    memory
                        .write(
                            &mut c,
                            out_len as usize,
                            &(bytes.len() as i32).to_le_bytes(),
                        )
                        .unwrap();
                    1
                },
            )
            .unwrap();
    }
    let mut store = Store::new(&engine, ());
    let instance = linker.instantiate(&mut store, &module).unwrap();
    let memory = instance.get_memory(&mut store, "memory").unwrap();
    let mut call = |f: &str| {
        let alloc = instance
            .get_typed_func::<i32, i32>(&mut store, "__pack_alloc")
            .unwrap();
        let input = pack::encode(&Value::Tuple(vec![])).unwrap();
        let ptr = alloc.call(&mut store, input.len() as i32).unwrap();
        let slots = alloc.call(&mut store, 8).unwrap();
        memory.write(&mut store, ptr as usize, &input).unwrap();
        let status = instance
            .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, f)
            .unwrap()
            .call(&mut store, (ptr, input.len() as i32, slots, slots + 4))
            .unwrap();
        assert_eq!(status, 0, "{f}");
        let mut pl = [0u8; 8];
        memory.read(&store, slots as usize, &mut pl).unwrap();
        let p = u32::from_le_bytes(pl[..4].try_into().unwrap()) as usize;
        let l = u32::from_le_bytes(pl[4..].try_into().unwrap()) as usize;
        let mut out = vec![0; l];
        memory.read(&store, p, &mut out).unwrap();
        pack::decode(&out).unwrap()
    };
    assert_eq!(call("t-big"), Value::S64(big));
    assert_eq!(call("t-f"), Value::F64(f));
    assert_eq!(call("t-s"), Value::String("text".into()));
    assert_eq!(call("t-opt"), Value::S64(big));
    assert_eq!(call("t-res"), Value::S64(big));
    assert_eq!(call("t-res-err"), Value::F64(f));
}

/// An export taking a record decodes its fields (strings, a list, an s32), alone and as
/// one of several parameters. The fixed-offset record decoder read only scalar fields, so
/// a string field decoded empty; record parameters now go through the recursive decoder
/// (compiled Wisp M3: a record crossing back into a package, eventmodel's event).
#[test]
fn an_export_taking_a_record_decodes_its_fields() {
    let src = r#"
(record r0 (a string) (xs (list string)) (n s32) (b string))
(fn show ((x r0)) string
  (string-append (r0.a x) (string-append (list-get (r0.xs x) 1) (r0.b x))))
(export (fn alone ((x r0)) string (show x)))
(export (fn second ((k s32) (x r0)) string (show x)))
(export (fn count ((k s32) (x r0)) s32 (i32.add k (r0.n x))))
"#;
    let dir = std::env::temp_dir().join(format!("cgrf_record_param_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("program.wisp");
    std::fs::write(&file, src).unwrap();
    let wasm = compiler::compile(&file, &dir.join("program"), EmitOptions::default())
        .expect("compile")
        .wasm;
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::new(&engine, std::fs::read(wasm).unwrap()).unwrap();
    let mut store = Store::new(&engine, ());
    let instance = Instance::new(&mut store, &module, &[]).unwrap();
    let memory = instance.get_memory(&mut store, "memory").unwrap();
    let rec = Value::Record {
        type_name: "r0".into(),
        fields: vec![
            ("a".into(), Value::String("A".into())),
            (
                "xs".into(),
                Value::List {
                    elem_type: ValueType::String,
                    items: vec![Value::String("x".into()), Value::String("-".into())],
                },
            ),
            ("n".into(), Value::S32(40)),
            ("b".into(), Value::String("B".into())),
        ],
    };
    let mut call = |f: &str, input: Value| {
        let alloc = instance
            .get_typed_func::<i32, i32>(&mut store, "__pack_alloc")
            .unwrap();
        let bytes = pack::encode(&input).unwrap();
        let ptr = alloc.call(&mut store, bytes.len() as i32).unwrap();
        let slots = alloc.call(&mut store, 8).unwrap();
        memory.write(&mut store, ptr as usize, &bytes).unwrap();
        let status = instance
            .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, f)
            .unwrap()
            .call(&mut store, (ptr, bytes.len() as i32, slots, slots + 4))
            .unwrap();
        assert_eq!(status, 0, "{f}");
        let mut pl = [0u8; 8];
        memory.read(&store, slots as usize, &mut pl).unwrap();
        let p = u32::from_le_bytes(pl[..4].try_into().unwrap()) as usize;
        let l = u32::from_le_bytes(pl[4..].try_into().unwrap()) as usize;
        let mut out = vec![0; l];
        memory.read(&store, p, &mut out).unwrap();
        pack::decode(&out).unwrap()
    };
    assert_eq!(call("alone", rec.clone()), Value::String("A-B".into()));
    assert_eq!(
        call("second", Value::Tuple(vec![Value::S32(1), rec.clone()])),
        Value::String("A-B".into())
    );
    assert_eq!(
        call("count", Value::Tuple(vec![Value::S32(2), rec])),
        Value::S32(42)
    );
}

/// An import whose arguments include a record (after an s32) encodes a graph Pack reads as
/// that tuple. The record's encoder took over the wrapper's own tuple state, so the next

/// An import whose arguments include a record (after an s32) encodes a graph Pack reads as
/// that tuple. The record's encoder took over the wrapper's own tuple state, so the next
/// child index landed in the record's array and the root became the record (a cycle).
#[test]
fn an_import_with_a_record_argument_encodes_the_tuple() {
    use wasmtime::{Caller, Linker};
    let src = r#"
(record r0 (a string) (xs (list string)) (n s32) (b string))
(import probe f ((k s32) (x r0)) s32)
(export (fn go () s32 (f 7 (r0 "A" (list-push (list-push (list-new string) "x") "-") 40 "B"))))
"#;
    let dir = std::env::temp_dir().join(format!("cgrf_rec_arg_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("program.wisp");
    std::fs::write(&file, src).unwrap();
    let wasm = compiler::compile(&file, &dir.join("program"), EmitOptions::default())
        .expect("compile")
        .wasm;
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::new(&engine, std::fs::read(wasm).unwrap()).unwrap();
    let sent = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
    let keep = sent.clone();
    let mut linker = Linker::new(&engine);
    linker
        .func_wrap(
            "probe",
            "f",
            move |mut c: Caller<'_, ()>, p: i32, l: i32, _o: i32, _ol: i32| -> i32 {
                let memory = c.get_export("memory").unwrap().into_memory().unwrap();
                let mut bytes = vec![0; l as usize];
                memory.read(&c, p as usize, &mut bytes).unwrap();
                *keep.lock().unwrap() = bytes;
                -1
            },
        )
        .unwrap();
    let mut store = Store::new(&engine, ());
    let instance = linker.instantiate(&mut store, &module).unwrap();
    let _ = instance
        .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, "go")
        .unwrap()
        .call(&mut store, (0, 0, 0, 0));
    let bytes = sent.lock().unwrap().clone();
    let rec = Value::Record {
        type_name: "r0".into(),
        fields: vec![
            ("a".into(), Value::String("A".into())),
            (
                "xs".into(),
                Value::List {
                    elem_type: ValueType::String,
                    items: vec![Value::String("x".into()), Value::String("-".into())],
                },
            ),
            ("n".into(), Value::S32(40)),
            ("b".into(), Value::String("B".into())),
        ],
    };
    assert_eq!(
        pack::decode(&bytes).unwrap(),
        Value::Tuple(vec![Value::S32(7), rec])
    );
}

/// ivo: a record parameter with a 64-bit field keeps its full value (the recursive record arm
/// stores fields as i32 until 3ceba0ec, so such a record stays on the fixed-offset decoder).
#[test]
fn an_export_taking_a_record_with_a_wide_field_keeps_it() {
    let src = r#"
(record w (big s64) (n s32))
(export (fn big-of ((x w)) s64 (w.big x)))
"#;
    let dir = std::env::temp_dir().join(format!("cgrf_wide_param_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("program.wisp");
    std::fs::write(&file, src).unwrap();
    let wasm = compiler::compile(&file, &dir.join("program"), EmitOptions::default())
        .expect("compile")
        .wasm;
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::new(&engine, std::fs::read(wasm).unwrap()).unwrap();
    let mut store = Store::new(&engine, ());
    let instance = Instance::new(&mut store, &module, &[]).unwrap();
    let memory = instance.get_memory(&mut store, "memory").unwrap();
    let input = Value::Record {
        type_name: "w".into(),
        fields: vec![
            ("big".into(), Value::S64(5_000_000_000)),
            ("n".into(), Value::S32(1)),
        ],
    };
    let alloc = instance
        .get_typed_func::<i32, i32>(&mut store, "__pack_alloc")
        .unwrap();
    let bytes = pack::encode(&input).unwrap();
    let ptr = alloc.call(&mut store, bytes.len() as i32).unwrap();
    let slots = alloc.call(&mut store, 8).unwrap();
    memory.write(&mut store, ptr as usize, &bytes).unwrap();
    let status = instance
        .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, "big-of")
        .unwrap()
        .call(&mut store, (ptr, bytes.len() as i32, slots, slots + 4))
        .unwrap();
    assert_eq!(status, 0);
    let mut pl = [0u8; 8];
    memory.read(&store, slots as usize, &mut pl).unwrap();
    let p = u32::from_le_bytes(pl[..4].try_into().unwrap()) as usize;
    let l = u32::from_le_bytes(pl[4..].try_into().unwrap()) as usize;
    let mut out = vec![0; l];
    memory.read(&store, p, &mut out).unwrap();
    assert_eq!(pack::decode(&out).unwrap(), Value::S64(5_000_000_000));
}
