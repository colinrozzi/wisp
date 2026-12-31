use std::path::PathBuf;
use std::sync::OnceLock;

use granite::compiler::{self, EmitOptions};
use pack::abi::{Value, ValueType};
use wasmtime::{Config, Engine, Instance, Memory, Module, Store};

fn package() -> &'static PathBuf {
    static PACKAGE: OnceLock<PathBuf> = OnceLock::new();
    PACKAGE.get_or_init(|| {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        let out = root.join(format!("target/contract-boundary/{}/b", std::process::id()));
        compiler::compile(
            &root.join("tests/fixtures/contract_boundary.wisp"),
            &out,
            EmitOptions::default(),
        )
        .unwrap()
        .wasm
    })
}

#[derive(Debug)]
enum Outcome {
    Ok(Value),
    Status(i32),
    #[allow(dead_code)] // shown in a failing assertion's message
    Trap(String),
}

fn compiled() -> &'static (Engine, Module) {
    static COMPILED: OnceLock<(Engine, Module)> = OnceLock::new();
    COMPILED.get_or_init(|| {
        let mut config = Config::new();
        config.wasm_tail_call(true);
        let engine = Engine::new(&config).unwrap();
        let module = Module::from_file(&engine, package()).unwrap();
        (engine, module)
    })
}

/// Call an export with raw input, in a fresh instance.
fn call_raw(name: &str, input: &[u8]) -> Outcome {
    let (engine, module) = compiled();
    let mut store = Store::new(engine, ());
    let instance = Instance::new(&mut store, module, &[]).unwrap();
    let memory: Memory = instance.get_memory(&mut store, "memory").unwrap();
    let alloc = instance
        .get_typed_func::<i32, i32>(&mut store, "__pack_alloc")
        .unwrap();
    let ptr = alloc.call(&mut store, input.len().max(1) as i32).unwrap();
    let slots = alloc.call(&mut store, 8).unwrap();
    memory.write(&mut store, ptr as usize, input).unwrap();
    let f = instance
        .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, name)
        .unwrap();
    match f.call(&mut store, (ptr, input.len() as i32, slots, slots + 4)) {
        Err(e) => Outcome::Trap(format!("{e}").lines().next().unwrap_or("").to_string()),
        Ok(0) => {
            let mut pl = [0u8; 8];
            memory.read(&store, slots as usize, &mut pl).unwrap();
            let p = u32::from_le_bytes(pl[..4].try_into().unwrap()) as usize;
            let l = u32::from_le_bytes(pl[4..].try_into().unwrap()) as usize;
            let mut out = vec![0; l];
            memory.read(&store, p, &mut out).unwrap();
            Outcome::Ok(
                pack::decode(&out).unwrap_or_else(|e| panic!("{name}: output {out:?}: {e:?}")),
            )
        }
        Ok(s) => Outcome::Status(s),
    }
}

fn tree(case_name: &str, tag: usize, payload: Vec<Value>) -> Value {
    Value::Variant {
        type_name: "tree".into(),
        case_name: case_name.into(),
        tag,
        payload,
    }
}

fn trees(items: Vec<Value>) -> Value {
    let list = Value::List {
        elem_type: ValueType::Variant("tree".into()),
        items,
    };
    tree("node", 3, vec![list])
}

fn odd(type_name: &str, case_name: &str, payload: Value) -> Value {
    Value::Variant {
        type_name: type_name.into(),
        case_name: case_name.into(),
        tag: 0,
        payload: vec![payload],
    }
}

fn samples() -> Vec<(&'static str, Value)> {
    vec![
        ("u64", Value::U64(u64::MAX)),
        (
            "u16s",
            Value::List {
                elem_type: ValueType::U16,
                items: vec![Value::U16(u16::MAX)],
            },
        ),
        (
            "bools",
            Value::List {
                elem_type: ValueType::Bool,
                items: vec![Value::Bool(true), Value::Bool(false)],
            },
        ),
        (
            "tree",
            trees(vec![
                tree("leaf", 0, vec![]),
                tree("wide", 1, vec![Value::U64(1 << 40)]),
            ]),
        ),
        ("odd", odd("odd!", "no", Value::String("x".into()))),
        ("s32", Value::S32(7)),
        ("s64", Value::S64(7)),
        ("f64", Value::F64(1.5)),
        ("bool", Value::Bool(true)),
        ("string", Value::String("x".into())),
        (
            "bytes",
            Value::List {
                elem_type: ValueType::U8,
                items: vec![Value::U8(1)],
            },
        ),
        (
            "strings",
            Value::List {
                elem_type: ValueType::String,
                items: vec![Value::String("a".into())],
            },
        ),
        (
            "s32s",
            Value::List {
                elem_type: ValueType::S32,
                items: vec![Value::S32(1)],
            },
        ),
        (
            "option",
            Value::Option {
                inner_type: ValueType::String,
                value: Some(Box::new(Value::String("x".into()))),
            },
        ),
        (
            "option-s32",
            Value::Option {
                inner_type: ValueType::S32,
                value: Some(Box::new(Value::S32(1))),
            },
        ),
        (
            "result",
            Value::Result {
                ok_type: ValueType::S32,
                err_type: ValueType::String,
                value: Ok(Box::new(Value::S32(1))),
            },
        ),
        (
            "tuple",
            Value::Tuple(vec![Value::S32(1), Value::String("a".into())]),
        ),
        (
            "tuple-rev",
            Value::Tuple(vec![Value::String("a".into()), Value::S32(1)]),
        ),
        (
            "point",
            Value::Record {
                type_name: "point".into(),
                fields: vec![("x".into(), Value::S32(1)), ("y".into(), Value::S32(2))],
            },
        ),
        (
            "point-str",
            Value::Record {
                type_name: "point".into(),
                fields: vec![
                    ("x".into(), Value::String("1".into())),
                    ("y".into(), Value::S32(2)),
                ],
            },
        ),
        (
            "lls",
            Value::List {
                elem_type: ValueType::List(Box::new(ValueType::String)),
                items: vec![
                    Value::List {
                        elem_type: ValueType::String,
                        items: vec![Value::String("a".into())],
                    },
                    Value::List {
                        elem_type: ValueType::String,
                        items: vec![],
                    },
                ],
            },
        ),
        (
            "mix",
            Value::Tuple(vec![
                Value::S32(5),
                Value::String("n".into()),
                Value::List {
                    elem_type: ValueType::String,
                    items: vec![Value::String("t".into())],
                },
                Value::Option {
                    inner_type: ValueType::String,
                    value: None,
                },
                Value::S64(1 << 40),
                Value::F64(2.5),
            ]),
        ),
    ]
}

/// Each export, and the sample its parameter accepts.
fn exports() -> Vec<(&'static str, &'static str)> {
    vec![
        ("s32-id", "s32"),
        ("s64-id", "s64"),
        ("f64-id", "f64"),
        ("bool-id", "bool"),
        ("string-id", "string"),
        ("bytes-id", "bytes"),
        ("strings-id", "strings"),
        ("option-id", "option"),
        ("result-id", "result"),
        ("tuple-id", "tuple"),
        ("point-y", "point"),
        ("lls-id", "lls"),
        ("mix-id", "mix"),
        ("u64-id", "u64"),
        ("u16s-id", "u16s"),
        ("bools-id", "bools"),
        ("tree-id", "tree"),
        ("odd-id", "odd"),
    ]
}

/// What an export answers for its accepted sample: the value itself, or for
/// point-y the point's y.
fn echoed(name: &str, v: &Value) -> Value {
    if name == "point-y" {
        Value::S32(2)
    } else {
        v.clone()
    }
}

fn sample(label: &str) -> Value {
    samples().into_iter().find(|(l, _)| *l == label).unwrap().1
}

/// `v` as the input to an export taking `accepts`. An only parameter that is a tuple
/// comes in the argument tuple; any other may come bare, and "mix" is one itself.
fn argument(accepts: &str, v: Value) -> Value {
    if accepts == "tuple" {
        Value::Tuple(vec![v])
    } else {
        v
    }
}

// A value of the declared type decodes as itself; every other sample is
// refused with the error status: never decoded as something else, never a trap.
#[test]
fn test_exports_refuse_values_of_other_types() {
    for (name, accepts) in exports() {
        for (label, v) in samples() {
            let input = argument(accepts, v.clone());
            let got = call_raw(name, &pack::encode(&input).unwrap());
            if label == accepts {
                match got {
                    Outcome::Ok(out) => assert_eq!(out, echoed(name, &v), "{name} <- {label}"),
                    other => panic!("{name} <- {label}: {other:?}"),
                }
            } else {
                assert!(
                    matches!(got, Outcome::Status(-1)),
                    "{name} <- {label}: {got:?}"
                );
            }
        }
    }
}

// A single argument may also come wrapped in a one-element tuple (theater's
// form), and is decoded the same.
#[test]
fn test_exports_take_a_wrapped_argument() {
    for (name, accepts) in exports() {
        if accepts == "mix" {
            continue; // several parameters: the argument tuple itself
        }
        let v = sample(accepts);
        let wrapped = Value::Tuple(vec![v.clone()]);
        match call_raw(name, &pack::encode(&wrapped).unwrap()) {
            Outcome::Ok(out) => assert_eq!(out, echoed(name, &v), "{name}"),
            other => panic!("{name} <- wrapped: {other:?}"),
        }
    }
}

// A tuple is never read as the argument tuple: bare, its items are two arguments, and
// the export takes one (t-64f9d6).
#[test]
fn test_an_only_tuple_parameter_is_one_argument() {
    for items in [
        vec![Value::S32(1), Value::String("a".into())],
        vec![Value::S32(1)],
        vec![],
        vec![sample("tuple"), sample("tuple")],
        vec![Value::Tuple(vec![sample("tuple")])],
    ] {
        let input = Value::Tuple(items);
        let got = call_raw("tuple-id", &pack::encode(&input).unwrap());
        assert!(matches!(got, Outcome::Status(-1)), "{input:?}: {got:?}");
    }
}

// Malformed buffers: refused before any read, for every export.
#[test]
fn test_exports_refuse_malformed_input() {
    for (name, accepts) in exports() {
        let good = pack::encode(&argument(accepts, sample(accepts))).unwrap();
        let mut cases: Vec<(String, Vec<u8>)> = vec![
            ("empty".into(), vec![]),
            ("garbage".into(), vec![0xff; 64]),
            ("bad magic".into(), {
                let mut b = good.clone();
                b[0] = b'X';
                b
            }),
            ("bad version".into(), {
                let mut b = good.clone();
                b[4] = 2;
                b
            }),
            ("trailing byte".into(), {
                let mut b = good.clone();
                b.push(0);
                b
            }),
            ("zero nodes".into(), {
                let mut b = good.clone();
                b[8..12].copy_from_slice(&0u32.to_le_bytes());
                b
            }),
            ("root not last".into(), {
                let mut b = good.clone();
                b[12..16].copy_from_slice(&0u32.to_le_bytes());
                b
            }),
            ("huge node count".into(), {
                let mut b = good.clone();
                b[8..12].copy_from_slice(&u32::MAX.to_le_bytes());
                b
            }),
        ];
        // every truncation, which is where a read past the input came from
        for n in 0..good.len() {
            cases.push((format!("truncated to {n}"), good[..n].to_vec()));
        }
        // the first node's payload length off by one either way
        for delta in [-1i64, 1, 1 << 20] {
            let mut b = good.clone();
            let pl = u32::from_le_bytes(b[20..24].try_into().unwrap()) as i64 + delta;
            b[20..24].copy_from_slice(&(pl as u32).to_le_bytes());
            cases.push((format!("payload length {delta:+}"), b));
        }
        for (label, bytes) in cases {
            let got = call_raw(name, &bytes);
            if label == "root not last" && bytes == good {
                continue; // a one-node value already has its root at 0
            }
            assert!(
                matches!(got, Outcome::Status(-1)),
                "{name} <- {label}: {got:?}"
            );
        }
    }
}

// A child index pointing at its parent or a later node (a cycle), or a node
// used twice, is refused.
#[test]
fn test_exports_refuse_cycles_and_shared_nodes() {
    // strings-id with ["a"]: node 0 the string, node 1 the list [tag 06][count 1][child 0]
    let good = pack::encode(&sample("strings")).unwrap();
    assert!(matches!(call_raw("strings-id", &good), Outcome::Ok(_)));
    let child_at = good.len() - 4;
    for (label, child) in [("self", 1u32), ("later", 2), ("huge", u32::MAX)] {
        let mut b = good.clone();
        b[child_at..].copy_from_slice(&child.to_le_bytes());
        assert!(
            matches!(call_raw("strings-id", &b), Outcome::Status(-1)),
            "{label}"
        );
    }
    // ["a", "a"] with both children pointing at node 0: a DAG, not the encoder's tree
    let two = Value::List {
        elem_type: ValueType::String,
        items: vec![Value::String("a".into()), Value::String("a".into())],
    };
    let mut b = pack::encode(&two).unwrap();
    let n = b.len();
    b[n - 4..].copy_from_slice(&0u32.to_le_bytes());
    assert!(matches!(call_raw("strings-id", &b), Outcome::Status(-1)));
}

// Strings must be UTF-8.
#[test]
fn test_exports_refuse_invalid_utf8() {
    for bad in [
        &[0xff][..],
        &[0xc0, 0x80],
        &[0xed, 0xa0, 0x80],
        &[0xf4, 0x90, 0x80, 0x80],
        &[0xe2, 0x82],
    ] {
        let mut b = pack::encode(&Value::String("x".repeat(bad.len()))).unwrap();
        let n = b.len();
        b[n - bad.len()..].copy_from_slice(bad);
        assert!(
            matches!(call_raw("string-id", &b), Outcome::Status(-1)),
            "{bad:x?}"
        );
    }
    for good in ["", "λ", "🌍", "\u{10ffff}", "\u{ffff}"] {
        let v = Value::String(good.into());
        assert!(
            matches!(call_raw("string-id", &pack::encode(&v).unwrap()), Outcome::Ok(ref o) if *o == v),
            "{good:?}"
        );
    }
}

/// A CGRF v3 buffer from (kind, payload) nodes and a root index.
fn cgrf(root: u32, nodes: &[(u8, Vec<u8>)]) -> Vec<u8> {
    let mut b = b"CGRF".to_vec();
    b.extend_from_slice(&3u16.to_le_bytes());
    b.extend_from_slice(&0u16.to_le_bytes());
    b.extend_from_slice(&(nodes.len() as u32).to_le_bytes());
    b.extend_from_slice(&root.to_le_bytes());
    for (kind, payload) in nodes {
        b.extend_from_slice(&[*kind, 0, 0, 0]);
        b.extend_from_slice(&(payload.len() as u32).to_le_bytes());
        b.extend_from_slice(payload);
    }
    b
}

fn u32s(xs: &[u32]) -> Vec<u8> {
    xs.iter().flat_map(|x| x.to_le_bytes()).collect()
}

// Granite's encoder writes the root first and its children after (Pack's writes
// them first): a Granite module calling another's export sends that order, and
// it is accepted, as Pack's decoder accepts it.
#[test]
fn test_exports_take_any_node_order() {
    let tuple = |a: u32, b: u32| (0x0B, u32s(&[2, a, b]));
    let s32 = (0x02, 7i32.to_le_bytes().to_vec());
    let string = (0x06, [u32s(&[1]), b"a".to_vec()].concat());
    let want = sample("tuple");
    // the argument tuple, holding the tuple
    let args = |i: u32| (0x0B, u32s(&[1, i]));
    // root first: args, tuple, s32, string
    let first = cgrf(0, &[args(1), tuple(2, 3), s32.clone(), string.clone()]);
    // root in the middle: s32, args, tuple, string
    let middle = cgrf(1, &[s32.clone(), args(2), tuple(0, 3), string.clone()]);
    for bytes in [first, middle] {
        match call_raw("tuple-id", &bytes) {
            Outcome::Ok(out) => assert_eq!(
                out,
                Value::Tuple(vec![Value::S32(7), Value::String("a".into())]),
                "{want:?}"
            ),
            other => panic!("{other:?}"),
        }
    }
    // but every node must be reached once: a stray extra node is refused
    let stray = cgrf(0, &[args(1), tuple(2, 3), s32.clone(), string.clone(), s32]);
    assert!(matches!(call_raw("tuple-id", &stray), Outcome::Status(-1)));
}

// Every read a decoder makes goes through a checked helper (lux's condition 1):
// no raw load or memory.copy is left between an export's validation and its
// call, so a validator bug still can't read past the input.
#[test]
fn test_decode_sections_have_only_checked_reads() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let out = root.join(format!(
        "target/contract-boundary/{}/wat",
        std::process::id()
    ));
    let opts = EmitOptions {
        wat: true,
        ..EmitOptions::default()
    };
    let compiled = compiler::compile(
        &root.join("tests/fixtures/contract_boundary.wisp"),
        &out,
        opts,
    )
    .unwrap();
    let wat = std::fs::read_to_string(compiled.wat.unwrap()).unwrap();
    let mut checked = 0;
    for (name, _) in exports() {
        let start = wat.find(&format!("(func ${name}__export")).unwrap();
        let body = &wat[start..];
        let call = body.find(&format!("call ${name}\n")).unwrap();
        let decode = &body[body.find("Decode input parameters").unwrap()..call];
        // the one raw load allowed: the codec's own stack of saved locals,
        // marked by the transform (`;; codec stack, not input`)
        let mut marked = false;
        for line in decode.lines().map(str::trim) {
            let raw = line.starts_with("memory.copy")
                || (line.contains(".load") && !line.starts_with("call "));
            assert!(!raw || marked, "{name}: unchecked read `{line}`");
            marked = line == ";; codec stack, not input";
        }
        checked += decode.matches("call $__cgrf_rd.").count();
    }
    // and so do the variants' decoders, which the exports call
    let mut decoders = 0;
    for (start, _) in wat.match_indices("(func $__cgrf_dec.") {
        let body = &wat[start..];
        let body = &body[..body.find("\n  )").unwrap()];
        let mut marked = false;
        for line in body.lines().map(str::trim) {
            let raw = line.starts_with("memory.copy")
                || (line.contains(".load") && !line.starts_with("call "));
            assert!(
                !raw || marked,
                "a variant's decoder: unchecked read `{line}`"
            );
            marked = line == ";; codec stack, not input";
        }
        checked += body.matches("call $__cgrf_rd.").count();
        decoders += 1;
    }
    assert_eq!(decoders, 3);
    assert!(checked > 0);
}

// ---- fuzzing (lux's condition 3) ------------------------------------------
//
// Random values of each export's type, then random and mutated inputs. Pack's
// own decoder is the oracle: whenever an export accepts an input, Pack must
// decode that input to a value of the declared type, and the export must answer
// exactly it. Everything else must be refused with -1; nothing may trap.
// Seeded, so CI is repeatable: FUZZ_SEED and FUZZ_CASES (per export) override.

struct Rng(u64);

impl Rng {
    fn next(&mut self) -> u64 {
        // xorshift64*
        self.0 ^= self.0 >> 12;
        self.0 ^= self.0 << 25;
        self.0 ^= self.0 >> 27;
        self.0.wrapping_mul(0x2545F4914F6CDD1D)
    }
    fn below(&mut self, n: usize) -> usize {
        (self.next() % n.max(1) as u64) as usize
    }
    fn string(&mut self) -> String {
        let pool = [
            'a',
            'z',
            ' ',
            '0',
            '\n',
            'λ',
            'é',
            '🌍',
            '\u{10ffff}',
            '\u{7f}',
            '"',
        ];
        (0..self.below(12))
            .map(|_| pool[self.below(pool.len())])
            .collect()
    }
    fn s32(&mut self) -> i32 {
        [0, 1, -1, i32::MAX, i32::MIN, self.next() as i32][self.below(6)]
    }
}

fn random_tree(rng: &mut Rng, depth: usize) -> Value {
    match rng.below(if depth == 0 { 3 } else { 6 }) {
        0 => tree("leaf", 0, vec![]),
        1 => tree("wide", 1, vec![Value::U64(rng.next())]),
        2 => tree(
            "pair",
            2,
            vec![Value::String(rng.string()), Value::F32(rng.s32() as f32)],
        ),
        3 => {
            let n = rng.below(4);
            trees((0..n).map(|_| random_tree(rng, depth - 1)).collect())
        }
        4 => {
            let value = (rng.below(2) == 1).then(|| Box::new(random_tree(rng, depth - 1)));
            let inner_type = ValueType::Variant("tree".into());
            tree("maybe", 4, vec![Value::Option { inner_type, value }])
        }
        _ => tree("other", 5, vec![odd("odd?", "yes", Value::S32(rng.s32()))]),
    }
}

fn random_value(rng: &mut Rng, accepts: &str) -> Value {
    let string = |rng: &mut Rng| Value::String(rng.string());
    match accepts {
        "s32" => Value::S32(rng.s32()),
        "s64" => Value::S64(rng.next() as i64),
        "f64" => Value::F64([0.0, -1.5, 1e300, f64::MIN_POSITIVE, rng.next() as f64][rng.below(5)]),
        "bool" => Value::Bool(rng.below(2) == 1),
        "string" => string(rng),
        "bytes" => Value::List {
            elem_type: ValueType::U8,
            items: (0..rng.below(40))
                .map(|_| Value::U8(rng.next() as u8))
                .collect(),
        },
        "strings" => Value::List {
            elem_type: ValueType::String,
            items: (0..rng.below(6)).map(|_| string(rng)).collect(),
        },
        "option" => Value::Option {
            inner_type: ValueType::String,
            value: (rng.below(2) == 1).then(|| Box::new(string(rng))),
        },
        "result" => Value::Result {
            ok_type: ValueType::S32,
            err_type: ValueType::String,
            value: if rng.below(2) == 1 {
                Ok(Box::new(Value::S32(rng.s32())))
            } else {
                Err(Box::new(string(rng)))
            },
        },
        "tuple" => Value::Tuple(vec![Value::S32(rng.s32()), string(rng)]),
        "point" => Value::Record {
            type_name: "point".into(),
            fields: vec![
                ("x".into(), Value::S32(rng.s32())),
                ("y".into(), Value::S32(rng.s32())),
            ],
        },
        "u64" => Value::U64(rng.next()),
        "u16s" => Value::List {
            elem_type: ValueType::U16,
            items: (0..rng.below(9))
                .map(|_| Value::U16(rng.next() as u16))
                .collect(),
        },
        "bools" => Value::List {
            elem_type: ValueType::Bool,
            items: (0..rng.below(9))
                .map(|_| Value::Bool(rng.below(2) == 1))
                .collect(),
        },
        "tree" => random_tree(rng, 4),
        "odd" => odd("odd!", "no", string(rng)),
        "mix" => Value::Tuple(vec![
            Value::S32(rng.s32()),
            string(rng),
            Value::List {
                elem_type: ValueType::String,
                items: (0..rng.below(4)).map(|_| string(rng)).collect(),
            },
            Value::Option {
                inner_type: ValueType::String,
                value: (rng.below(2) == 1).then(|| Box::new(string(rng))),
            },
            Value::S64(rng.next() as i64),
            Value::F64([0.0, -1.5, 1e300, rng.next() as f64][rng.below(4)]),
        ]),
        "lls" => Value::List {
            elem_type: ValueType::List(Box::new(ValueType::String)),
            items: (0..rng.below(4))
                .map(|_| Value::List {
                    elem_type: ValueType::String,
                    items: (0..rng.below(4)).map(|_| string(rng)).collect(),
                })
                .collect(),
        },
        other => unreachable!("{other}"),
    }
}

/// Does `v` have the type an export with this sample label declares?
fn has_type(v: &Value, accepts: &str) -> bool {
    // Names aren't compared (cgrf_validate.rs), only positions and tags.
    if let ("tree" | "odd?" | "odd", Value::Variant { tag, payload, .. }) = (accepts, v) {
        return match (accepts, *tag, payload.as_slice()) {
            ("tree", 0, [])
            | ("tree", 1, [Value::U64(_)])
            | ("tree", 2, [Value::String(_), Value::F32(_)])
            | ("odd?", 0, [Value::S32(_)])
            | ("odd", 0, [Value::String(_)]) => true,
            (
                "tree",
                3,
                [
                    Value::List {
                        elem_type: ValueType::Variant(_),
                        items,
                    },
                ],
            ) => items.iter().all(|t| has_type(t, "tree")),
            (
                "tree",
                4,
                [
                    Value::Option {
                        inner_type: ValueType::Variant(_),
                        value,
                    },
                ],
            ) => value.as_deref().is_none_or(|t| has_type(t, "tree")),
            ("tree", 5, [other]) => has_type(other, "odd?"),
            _ => false,
        };
    }
    let strings = |items: &Vec<Value>| items.iter().all(|i| matches!(i, Value::String(_)));
    match (accepts, v) {
        ("s32", Value::S32(_))
        | ("s64", Value::S64(_))
        | ("f64", Value::F64(_))
        | ("bool", Value::Bool(_))
        | ("u64", Value::U64(_))
        | ("string", Value::String(_)) => true,
        ("u16s", Value::List { elem_type: ValueType::U16, .. })
        | ("bools", Value::List { elem_type: ValueType::Bool, .. }) => true,
        (
            "bytes",
            Value::List {
                elem_type: ValueType::U8,
                items,
            },
        ) => items.iter().all(|i| matches!(i, Value::U8(_))),
        (
            "strings",
            Value::List {
                elem_type: ValueType::String,
                items,
            },
        ) => strings(items),
        (
            "option",
            Value::Option {
                inner_type: ValueType::String,
                value,
            },
        ) => value
            .as_deref()
            .is_none_or(|i| matches!(i, Value::String(_))),
        (
            "result",
            Value::Result {
                ok_type: ValueType::S32,
                err_type: ValueType::String,
                value,
            },
        ) => match value {
            Ok(i) => matches!(**i, Value::S32(_)),
            Err(e) => matches!(**e, Value::String(_)),
        },
        ("tuple", Value::Tuple(items)) => {
            matches!(items.as_slice(), [Value::S32(_), Value::String(_)])
        }
        ("point", Value::Record { fields, .. }) => {
            fields.len() == 2 && fields.iter().all(|(_, f)| matches!(f, Value::S32(_)))
        }
        ("mix", Value::Tuple(items)) => match items.as_slice() {
            [Value::S32(_), Value::String(_), Value::List { elem_type: ValueType::String, items: tags }, Value::Option { inner_type: ValueType::String, value }, Value::S64(_), Value::F64(_)] => {
                strings(tags) && value.as_deref().is_none_or(|v| matches!(v, Value::String(_)))
            }
            _ => false,
        },
        ("lls", Value::List { elem_type: ValueType::List(inner), items }) => {
            **inner == ValueType::String
                && items.iter().all(|i| matches!(i, Value::List { elem_type: ValueType::String, items } if strings(items)))
        }
        _ => false,
    }
}

/// A variant with the names its type declares: an input's are never compared, and
/// the answer carries the declared ones.
fn declared_names(v: &Value, type_name: &str) -> Value {
    let Value::Variant { tag, payload, .. } = v else {
        unreachable!("{v:?}")
    };
    let elem_type = ValueType::Variant("tree".into());
    let (case_name, payload) = match (type_name, *tag, payload.as_slice()) {
        ("tree", 3, [Value::List { items, .. }]) => {
            let items = items.iter().map(|t| declared_names(t, "tree")).collect();
            ("node", vec![Value::List { elem_type, items }])
        }
        ("tree", 4, [Value::Option { value, .. }]) => {
            let value = value
                .as_deref()
                .map(|t| Box::new(declared_names(t, "tree")));
            let inner_type = elem_type;
            ("maybe", vec![Value::Option { inner_type, value }])
        }
        ("tree", 5, [other]) => ("other", vec![declared_names(other, "odd?")]),
        ("tree", tag, _) => (["leaf", "wide", "pair"][tag], payload.clone()),
        ("odd?", ..) => ("yes", payload.clone()),
        _ => ("no", payload.clone()),
    };
    Value::Variant {
        type_name: type_name.into(),
        case_name: case_name.into(),
        tag: *tag,
        payload,
    }
}

/// What an export answers for the value `v`, by Pack's reading of it.
fn answer_for(name: &str, v: &Value) -> Value {
    match (name, v) {
        ("point-y", Value::Record { fields, .. }) => fields[1].1.clone(),
        ("tree-id", v) => declared_names(v, "tree"),
        ("odd-id", v) => declared_names(v, "odd!"),
        _ => v.clone(),
    }
}

/// Equal, floats compared by their bits (NaN equals itself) at any depth:
/// the same Pack encoding.
fn same(a: &Value, b: &Value) -> bool {
    pack::encode(a).unwrap() == pack::encode(b).unwrap()
}

fn mutate(rng: &mut Rng, good: &[u8], other: &[u8]) -> Vec<u8> {
    let mut b = good.to_vec();
    for _ in 0..1 + rng.below(3) {
        let n = b.len().max(1);
        match rng.below(7) {
            0 if !b.is_empty() => {
                let i = rng.below(n);
                b[i] ^= 1 << rng.below(8);
            }
            1 if !b.is_empty() => {
                let i = rng.below(n);
                b[i] = rng.next() as u8;
            }
            2 => b.truncate(rng.below(n + 1)),
            3 => b.extend((0..1 + rng.below(8)).map(|_| rng.next() as u8)),
            4 if b.len() >= 4 => {
                // an interesting u32 anywhere: counts, lengths and indices live in u32s
                let i = rng.below(b.len() - 3);
                let len = b.len() as u32;
                let v = [0, 1, 2, 3, len, len - 1, u32::MAX, 0x8000_0000][rng.below(8)];
                b[i..i + 4].copy_from_slice(&v.to_le_bytes());
            }
            5 => {
                // splice another value's nodes onto this header, or the reverse
                let cut = 16.min(b.len()).min(other.len());
                b = [&b[..cut], &other[cut..]].concat();
            }
            _ => b = other.to_vec(),
        }
    }
    b
}

#[test]
fn test_fuzz_exports_against_pack_decoder() {
    let seed: u64 = std::env::var("FUZZ_SEED")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(0x5eed_c0de);
    let cases: usize = std::env::var("FUZZ_CASES")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(1500);
    let labels: Vec<&str> = exports().iter().map(|(_, a)| *a).collect();
    for (name, accepts) in exports() {
        let mut rng = Rng(seed ^ name.len() as u64 ^ (name.as_bytes()[0] as u64) << 32);
        for case in 0..cases {
            let good = pack::encode(&argument(accepts, random_value(&mut rng, accepts))).unwrap();
            let other_label = labels[rng.below(labels.len())];
            let other = pack::encode(&random_value(&mut rng, other_label)).unwrap();
            let input = if case % 4 == 0 {
                good.clone()
            } else {
                mutate(&mut rng, &good, &other)
            };
            let got = call_raw(name, &input);
            let ctx = || format!("{name} case {case} (FUZZ_SEED={seed}): input {input:?}");
            match got {
                Outcome::Ok(out) => {
                    // Only now ask Pack: its decoder sizes buffers from the input's
                    // counts before checking them, so on a refused input it can ask
                    // for hundreds of GB (and abort where memory isn't overcommitted).
                    // An accepted input has passed the validator, so its counts fit.
                    let pack_reads = pack::decode(&input).ok().map(|v| match v {
                        Value::Tuple(mut items) if items.len() == 1 => items.remove(0),
                        v => v,
                    });
                    let v = pack_reads
                        .as_ref()
                        .unwrap_or_else(|| panic!("accepted what Pack refuses: {}", ctx()));
                    assert!(
                        has_type(v, accepts),
                        "accepted a value of another type: {}",
                        ctx()
                    );
                    assert!(
                        same(&out, &answer_for(name, v)),
                        "answered {out:?}: {}",
                        ctx()
                    );
                }
                Outcome::Status(-1) => {}
                other => panic!("{other:?}: {}", ctx()),
            }
            if case % 4 == 0 {
                assert!(
                    matches!(call_raw(name, &input), Outcome::Ok(_)),
                    "refused a valid value: {}",
                    ctx()
                );
            }
        }
    }
}

// ---- the codec stack (lux on #184) ------------------------------------------
//
// Nested levels keep the codec's locals on a 4 KB stack. The codec is generated
// per type, so how deep it goes is the declared type's nesting, never the
// input's: a type crossing the boundary may nest 128 compound levels, which fit
// with room, and a recursive one is refused when compiling.

fn compile_source(name: &str, source: &str) -> Result<PathBuf, String> {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join(format!(
        "target/contract-boundary/{}/{name}",
        std::process::id()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let src = dir.join(format!("{name}.wisp"));
    std::fs::write(&src, source).unwrap();
    compiler::compile(&src, &dir.join(name), EmitOptions::default())
        .map(|c| c.wasm)
        .map_err(|e| format!("{e:#}"))
}

fn nested_list_type(levels: usize) -> String {
    let mut ty = "s32".to_string();
    for _ in 0..levels {
        ty = format!("(list {ty})");
    }
    ty
}

fn nested_list_value(levels: usize) -> Value {
    let mut v = Value::List {
        elem_type: ValueType::S32,
        items: vec![Value::S32(7)],
    };
    let mut ty = ValueType::List(Box::new(ValueType::S32));
    for _ in 1..levels {
        v = Value::List {
            elem_type: ty.clone(),
            items: vec![v],
        };
        ty = ValueType::List(Box::new(ty));
    }
    v
}

#[test]
fn test_boundary_types_nest_at_most_128_levels() {
    // 128 levels compile, and a value that deep goes through decode and encode
    let ty = nested_list_type(128);
    let wasm = compile_source("deep", &format!("(export (fn deep-id ((v {ty})) {ty} v))")).unwrap();
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::from_file(&engine, wasm).unwrap();
    let mut store = Store::new(&engine, ());
    let instance = Instance::new(&mut store, &module, &[]).unwrap();
    let memory = instance.get_memory(&mut store, "memory").unwrap();
    let alloc = instance
        .get_typed_func::<i32, i32>(&mut store, "__pack_alloc")
        .unwrap();
    let v = nested_list_value(128);
    let input = pack::encode(&v).unwrap();
    let ptr = alloc.call(&mut store, input.len() as i32).unwrap();
    let slots = alloc.call(&mut store, 8).unwrap();
    memory.write(&mut store, ptr as usize, &input).unwrap();
    let status = instance
        .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, "deep-id")
        .unwrap()
        .call(&mut store, (ptr, input.len() as i32, slots, slots + 4))
        .unwrap();
    assert_eq!(status, 0);
    let mut pl = [0u8; 8];
    memory.read(&store, slots as usize, &mut pl).unwrap();
    let p = u32::from_le_bytes(pl[..4].try_into().unwrap()) as usize;
    let l = u32::from_le_bytes(pl[4..].try_into().unwrap()) as usize;
    let mut out = vec![0; l];
    memory.read(&store, p, &mut out).unwrap();
    assert_eq!(pack::decode(&out).unwrap(), v);
    // 129 are refused when compiling
    let ty = nested_list_type(129);
    let err =
        compile_source("deeper", &format!("(export (fn deep-id ((v {ty})) s32 0))")).unwrap_err();
    assert!(err.contains("nested 129 levels deep"), "{err}");
}

#[test]
fn test_recursive_boundary_types_are_refused() {
    let err = compile_source(
        "tree",
        "(record tree (label string) (kids (list tree)))\n(export (fn leaves ((t tree)) s32 0))",
    )
    .unwrap_err();
    assert!(
        err.contains("recursive type") && err.contains("tree contains itself"),
        "{err}"
    );
}

// beck's repro: a list among several parameters came through empty (700).
#[test]
fn test_several_parameters_with_a_list() {
    let args = Value::Tuple(vec![
        Value::S32(7),
        Value::List {
            elem_type: ValueType::S32,
            items: vec![Value::S32(1), Value::S32(2), Value::S32(3)],
        },
    ]);
    match call_raw("two-list", &pack::encode(&args).unwrap()) {
        Outcome::Ok(out) => assert_eq!(out, Value::S32(703)),
        other => panic!("{other:?}"),
    }
}
