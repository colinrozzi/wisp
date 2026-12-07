// A record returned from an export is encoded as a CGRF record node (it used to
// encode no nodes at all), alone and inside the other compound types.
use std::path::PathBuf;
use std::sync::OnceLock;

use granite::compiler::{self, EmitOptions};
use pack::abi::{Value, ValueType};
use wasmtime::{Config, Engine, Instance, Module, Store};

fn compiled() -> &'static (Engine, Module) {
    static COMPILED: OnceLock<(Engine, Module)> = OnceLock::new();
    COMPILED.get_or_init(|| {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        let out = root.join(format!("target/record-return/{}/r", std::process::id()));
        let wasm = compiler::compile(
            &root.join("tests/fixtures/record_return.wisp"),
            &out,
            EmitOptions::default(),
        )
        .unwrap()
        .wasm;
        let mut config = Config::new();
        config.wasm_tail_call(true);
        let engine = Engine::new(&config).unwrap();
        let module = Module::from_file(&engine, wasm).unwrap();
        (engine, module)
    })
}

fn call(name: &str, input: Value) -> Value {
    let (engine, module) = compiled();
    let mut store = Store::new(engine, ());
    let instance = Instance::new(&mut store, module, &[]).unwrap();
    let memory = instance.get_memory(&mut store, "memory").unwrap();
    let alloc = instance
        .get_typed_func::<i32, i32>(&mut store, "__pack_alloc")
        .unwrap();
    let input = pack::encode(&input).unwrap();
    let ptr = alloc.call(&mut store, input.len() as i32).unwrap();
    let slots = alloc.call(&mut store, 8).unwrap();
    memory.write(&mut store, ptr as usize, &input).unwrap();
    let status = instance
        .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, name)
        .unwrap()
        .call(&mut store, (ptr, input.len() as i32, slots, slots + 4))
        .unwrap();
    assert_eq!(status, 0, "{name}");
    let mut pl = [0u8; 8];
    memory.read(&store, slots as usize, &mut pl).unwrap();
    let p = u32::from_le_bytes(pl[..4].try_into().unwrap()) as usize;
    let l = u32::from_le_bytes(pl[4..].try_into().unwrap()) as usize;
    let mut out = vec![0; l];
    memory.read(&store, p, &mut out).unwrap();
    pack::decode(&out).unwrap_or_else(|e| panic!("{name}: {out:?}: {e:?}"))
}

fn point(x: i32, y: i32) -> Value {
    Value::Record {
        type_name: "point".into(),
        fields: vec![("x".into(), Value::S32(x)), ("y".into(), Value::S32(y))],
    }
}

fn alice() -> Value {
    Value::Record {
        type_name: "person".into(),
        fields: vec![
            ("name".into(), Value::String("alice".into())),
            (
                "tags".into(),
                Value::List {
                    elem_type: ValueType::String,
                    items: vec![Value::String("a".into()), Value::String("λ".into())],
                },
            ),
            ("age".into(), Value::S32(41)),
            ("home".into(), point(3, 4)),
            ("score".into(), Value::F64(1.5)),
            ("big".into(), Value::S64(9_000_000_000)),
        ],
    }
}

fn person_type() -> ValueType {
    ValueType::Record("person".into())
}

#[test]
fn test_export_returns_a_record() {
    assert_eq!(call("make-point", Value::Tuple(vec![])), point(3, 4));
    assert_eq!(call("make-person", Value::Tuple(vec![])), alice());
}

#[test]
fn test_export_returns_a_record_inside_option_and_result() {
    assert_eq!(
        call("some-person", Value::Tuple(vec![])),
        Value::Option {
            inner_type: person_type(),
            value: Some(Box::new(alice()))
        }
    );
    assert_eq!(
        call("no-person", Value::Tuple(vec![])),
        Value::Option {
            inner_type: person_type(),
            value: None
        }
    );
    assert_eq!(
        call("ok-person", Value::Tuple(vec![])),
        Value::Result {
            ok_type: person_type(),
            err_type: ValueType::String,
            value: Ok(Box::new(alice()))
        }
    );
    assert_eq!(
        call("err-person", Value::Tuple(vec![])),
        Value::Result {
            ok_type: person_type(),
            err_type: ValueType::String,
            value: Err(Box::new(Value::String("nobody".into())))
        }
    );
}

#[test]
fn test_export_returns_records_inside_list_and_tuple() {
    assert_eq!(
        call("people", Value::Tuple(vec![])),
        Value::List {
            elem_type: person_type(),
            items: vec![alice(), alice()]
        }
    );
    assert_eq!(
        call("pair", Value::Tuple(vec![])),
        Value::Tuple(vec![point(5, 6), Value::String("p".into())])
    );
}

// A record goes in (decoded) and comes back out (encoded) unchanged.
#[test]
fn test_record_round_trips_through_an_export() {
    assert_eq!(call("echo-point", point(-7, 8)), point(-7, 8));
}

// lux (#185): the encoder's output is what the host decodes, so a record built
// from random field values must decode under Pack to exactly that record.
// Seeded; FUZZ_SEED and FUZZ_CASES override.
#[test]
fn test_fuzz_record_encoding_round_trips() {
    let seed: u64 = std::env::var("FUZZ_SEED")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(0x0185);
    let cases: usize = std::env::var("FUZZ_CASES")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(300);
    let mut state = seed | 1;
    let mut next = move || {
        // xorshift64*
        state ^= state >> 12;
        state ^= state << 25;
        state ^= state >> 27;
        state.wrapping_mul(0x2545F4914F6CDD1D)
    };
    let pool = ["", "a", "λ", "🌍", "hello world", "\"q\"", "\u{10ffff}"];
    for case in 0..cases {
        let mut pick = |n: usize| (next() % n as u64) as usize;
        let name: String = (0..pick(4)).map(|_| pool[pick(pool.len())]).collect();
        let (age, x, y) = (next() as i32, next() as i32, next() as i32);
        let score = (next() % 1_000_000) as f64 / 64.0;
        let big = next() as i64;
        let args = Value::Tuple(vec![
            Value::String(name.clone()),
            Value::S32(age),
            Value::S32(x),
            Value::S32(y),
            Value::F64(score),
            Value::S64(big),
        ]);
        // the export builds its tags as the name twice
        let tags = Value::List {
            elem_type: ValueType::String,
            items: vec![Value::String(name.clone()), Value::String(name.clone())],
        };
        let want = Value::Record {
            type_name: "person".into(),
            fields: vec![
                ("name".into(), Value::String(name)),
                ("tags".into(), tags),
                ("age".into(), Value::S32(age)),
                ("home".into(), point(x, y)),
                ("score".into(), Value::F64(score)),
                ("big".into(), Value::S64(big)),
            ],
        };
        assert_eq!(
            call("build-person", args),
            want,
            "case {case} (FUZZ_SEED={seed})"
        );
    }
}
