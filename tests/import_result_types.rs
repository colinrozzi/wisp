//! A host's result says which types its ok and err have, and the branch it doesn't use may
//! say anything: Theater writes unit there (its `result_host_fn`). A typed import must find
//! the value whatever is written, as Pack's decoder does. It took the declared types' sizes
//! for the written ones, and every `ok` of a `result<string string>` read as "".

use std::path::PathBuf;

use granite::compiler::{self, EmitOptions};
use pack::abi::{Value, ValueType};
use wasmtime::{Caller, Config, Engine, Linker, Module, Store};

const SOURCE: &str = r#"
(import host text () result<string string>)
(import host wide () result<u64 string>)
(import host nested () result<option<string> string>)
(export (fn probe-text () result<string string> (text)))
(export (fn probe-wide () result<u64 string> (wide)))
(export (fn probe-nested () result<option<string> string> (nested)))
"#;

fn compiled() -> PathBuf {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join(format!(
        "target/import-result-types-tests/{}",
        std::process::id()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let src = dir.join("probe.wisp");
    std::fs::write(&src, SOURCE).unwrap();
    compiler::compile(&src, &dir.join("probe"), EmitOptions::default())
        .unwrap()
        .wasm
}

/// What `probe-NAME` returns when the host answers `NAME` with `answer`.
fn relay(module: &Module, name: &str, answer: &Value) -> Value {
    let engine = module.engine();
    let mut linker = Linker::new(engine);
    for import in ["text", "wide", "nested"] {
        let bytes = pack::encode(answer).unwrap();
        linker
            .func_wrap(
                "host",
                import,
                move |mut caller: Caller<'_, ()>, _: i32, _: i32, ptr_slot: i32, len_slot: i32| {
                    let alloc = caller.get_export("__pack_alloc").unwrap();
                    let alloc = alloc.into_func().unwrap();
                    let alloc = alloc.typed::<i32, i32>(&caller).unwrap();
                    let len = bytes.len() as i32;
                    let ptr = alloc.call(&mut caller, len).unwrap();
                    let memory = caller.get_export("memory").unwrap().into_memory().unwrap();
                    for (at, data) in [
                        (ptr, &bytes[..]),
                        (ptr_slot, &ptr.to_le_bytes()),
                        (len_slot, &len.to_le_bytes()),
                    ] {
                        memory.write(&mut caller, at as usize, data).unwrap();
                    }
                    1
                },
            )
            .unwrap();
    }
    let mut store = Store::new(engine, ());
    let instance = linker.instantiate(&mut store, module).unwrap();
    let memory = instance.get_memory(&mut store, "memory").unwrap();
    let alloc = instance
        .get_typed_func::<i32, i32>(&mut store, "__pack_alloc")
        .unwrap();
    let arg = pack::encode(&Value::Tuple(vec![])).unwrap();
    let arg_ptr = alloc.call(&mut store, arg.len() as i32).unwrap();
    let slots = alloc.call(&mut store, 8).unwrap();
    memory.write(&mut store, arg_ptr as usize, &arg).unwrap();
    let status = instance
        .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, &format!("probe-{name}"))
        .unwrap()
        .call(&mut store, (arg_ptr, arg.len() as i32, slots, slots + 4))
        .unwrap();
    assert_eq!(status, 0, "{name}");
    let word = |at: usize| {
        let mut bytes = [0; 4];
        memory.read(&store, at, &mut bytes).unwrap();
        u32::from_le_bytes(bytes) as usize
    };
    let (ptr, len) = (word(slots as usize), word(slots as usize + 4));
    let mut bytes = vec![0; len];
    memory.read(&store, ptr, &mut bytes).unwrap();
    pack::decode(&bytes).unwrap()
}

#[test]
fn a_result_is_read_whatever_type_its_other_branch_names() {
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::from_file(&engine, compiled()).unwrap();

    let text = |s: &str| Value::String(s.into());
    let some = Value::Option {
        inner_type: ValueType::String,
        value: Some(Box::new(text("here"))),
    };
    let unit = ValueType::Tuple(vec![]);
    let long = ValueType::Record("a-rather-long-type-name".into());
    for (name, ok) in [
        ("text", text("sha256:8f43")),
        ("wide", Value::U64(1 << 40)),
        ("nested", some),
    ] {
        let ok_type = ok.infer_type();
        for other in [ValueType::String, unit.clone(), long.clone()] {
            for value in [Ok(Box::new(ok.clone())), Err(Box::new(text("no")))] {
                let (ok_type, err_type) = match &value {
                    Ok(_) => (ok_type.clone(), other.clone()),
                    Err(_) => (other.clone(), ValueType::String),
                };
                let answer = Value::Result {
                    ok_type,
                    err_type,
                    value: value.clone(),
                };
                let Value::Result { value: got, .. } = relay(&module, name, &answer) else {
                    panic!("{name}: not a result")
                };
                assert_eq!(got, value, "{name}, from {answer:?}");
            }
        }
    }
}
