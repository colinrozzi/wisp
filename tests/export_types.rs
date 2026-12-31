//! Every declared type works across the export boundary, or is refused when
//! compiling: values go in and come back through exports, checked by Pack's own
//! decoder. Built with the debug heap, so each call also checks every reference
//! count against the heap.

use std::path::PathBuf;

use granite::compiler::{self, EmitOptions};
use pack::abi::{Value, ValueType};
use wasmtime::{Caller, Linker, Memory, Module, Store};

#[path = "support/cgrf_guest.rs"]
mod cgrf_guest;
use cgrf_guest::Guest;

/// Past 32 bits, and with the top bit set: neither truncated nor sign-extended.
const WIDE: [u64; 4] = [0, (1 << 32) + 5, 0x8000_0000_0000_0001, u64::MAX];

fn compile(name: &str, source: &str) -> Result<PathBuf, String> {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join(format!("target/export-types/{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let src = dir.join(format!("{name}.wisp"));
    std::fs::write(&src, source).unwrap();
    let options = EmitOptions {
        debug_heap: true,
        ..EmitOptions::default()
    };
    compiler::compile(&src, &dir.join(name), options)
        .map(|c| c.wasm)
        .map_err(|e| format!("{e:#}"))
}

fn guest(name: &str, source: &str) -> Guest {
    let wasm = compile(name, source).unwrap();
    Guest::new(&Module::from_file(&cgrf_guest::engine(), wasm).unwrap())
}

fn unit() -> Value {
    Value::Tuple(vec![])
}

fn list(elem_type: ValueType, items: Vec<Value>) -> Value {
    Value::List { elem_type, items }
}

fn some(v: Value) -> Value {
    Value::Option {
        inner_type: v.infer_type(),
        value: Some(Box::new(v)),
    }
}

fn result(ok: ValueType, err: ValueType, value: Result<Value, Value>) -> Value {
    Value::Result {
        ok_type: ok,
        err_type: err,
        value: value.map(Box::new).map_err(Box::new),
    }
}

fn case(type_name: &str, case_name: &str, tag: usize, payload: Vec<Value>) -> Value {
    Value::Variant {
        type_name: type_name.into(),
        case_name: case_name.into(),
        tag,
        payload,
    }
}

fn record(type_name: &str, fields: Vec<(&str, Value)>) -> Value {
    Value::Record {
        type_name: type_name.into(),
        fields: fields.into_iter().map(|(n, v)| (n.into(), v)).collect(),
    }
}

#[test]
fn test_u64_round_trips_through_exports() {
    let mut g = guest(
        "u64",
        r#"
(record stamped (at u64) (n s32))
(export (fn id ((x u64)) u64 x))
(export (fn five () u64 (u64 5)))
(export (fn cast ((x s64)) u64 (u64 x)))
(export (fn back ((x u64)) s64 (s64 x)))
(export (fn two ((n s32) (x u64) (s string)) u64 x))
(export (fn list-id ((x (list u64))) (list u64) x))
(export (fn pushed ((x u64)) (list u64) (list-push (list-push (list-new u64) x) x)))
(export (fn set-get ((x u64)) u64
  (let (xs (list-push (list-new u64) (u64 1)))
    (let (n (list-set! xs 0 x)) (list-get xs 0)))))
(export (fn option-id ((x (option u64))) (option u64) x))
(export (fn some-of ((x u64)) (option u64) (some u64 x)))
(export (fn result-id ((x (result u64 string))) (result u64 string) x))
(export (fn ok-of ((x u64)) (result u64 string) (ok u64 string x)))
(export (fn err-of ((x u64)) (result string u64) (err string u64 x)))
(export (fn tuple-of ((x u64)) (tuple u64 s32 u64) (tuple x 7 x)))
(export (fn record-id ((r stamped)) stamped r))
"#,
    );
    let u64s = |v: &[u64]| list(ValueType::U64, v.iter().map(|x| Value::U64(*x)).collect());
    assert_eq!(g.call("five", unit()), Value::U64(5));
    for x in WIDE {
        let v = Value::U64(x);
        assert_eq!(g.call("id", v.clone()), v);
        assert_eq!(g.call("id", Value::Tuple(vec![v.clone()])), v);
        assert_eq!(g.call("cast", Value::S64(x as i64)), v);
        assert_eq!(g.call("back", v.clone()), Value::S64(x as i64));
        let args = Value::Tuple(vec![Value::S32(1), v.clone(), Value::String("s".into())]);
        assert_eq!(g.call("two", args), v);
        assert_eq!(g.call("pushed", v.clone()), u64s(&[x, x]));
        assert_eq!(g.call("set-get", v.clone()), v);
        assert_eq!(g.call("option-id", some(v.clone())), some(v.clone()));
        assert_eq!(g.call("some-of", v.clone()), some(v.clone()));
        let ok = result(ValueType::U64, ValueType::String, Ok(v.clone()));
        assert_eq!(g.call("result-id", ok.clone()), ok);
        assert_eq!(g.call("ok-of", v.clone()), ok);
        assert_eq!(
            g.call("err-of", v.clone()),
            result(ValueType::String, ValueType::U64, Err(v.clone()))
        );
        assert_eq!(
            g.call("tuple-of", v.clone()),
            Value::Tuple(vec![v.clone(), Value::S32(7), v.clone()])
        );
        let r = record("stamped", vec![("at", v), ("n", Value::S32(-1))]);
        assert_eq!(g.call("record-id", r.clone()), r);
    }
    for v in [u64s(&[]), u64s(&WIDE)] {
        assert_eq!(g.call("list-id", v.clone()), v);
    }
}

#[test]
fn test_narrow_lists_round_trip_through_exports() {
    let mut g = guest(
        "narrow",
        r#"
(export (fn u16-new () (list u16) (list-push (list-new u16) (u16 5))))
(export (fn u16-id ((x (list u16))) (list u16) x))
(export (fn u32-new () (list u32) (list-push (list-new u32) (u32 5))))
(export (fn u32-id ((x (list u32))) (list u32) x))
(export (fn bool-id ((x (list bool))) (list bool) x))
(export (fn u16-at ((x (list u16)) (i s32)) u16 (list-get x i)))
(export (fn nested-id ((x (list (list u16)))) (list (list u16)) x))
(export (fn option-id ((x (option (list u32)))) (option (list u32)) x))
"#,
    );
    let u16s = |v: &[u16]| list(ValueType::U16, v.iter().map(|x| Value::U16(*x)).collect());
    let u32s = |v: &[u32]| list(ValueType::U32, v.iter().map(|x| Value::U32(*x)).collect());
    let bools = list(
        ValueType::Bool,
        [true, false, true].map(Value::Bool).to_vec(),
    );
    assert_eq!(g.call("u16-new", unit()), u16s(&[5]));
    assert_eq!(g.call("u32-new", unit()), u32s(&[5]));
    for (name, v) in [
        ("u16-id", u16s(&[])),
        ("u16-id", u16s(&[1, 0x8000, u16::MAX])),
        ("u32-id", u32s(&[1, 0x8000_0000, u32::MAX])),
        ("bool-id", bools),
        (
            "nested-id",
            list(
                ValueType::List(Box::new(ValueType::U16)),
                vec![u16s(&[1, 2]), u16s(&[]), u16s(&[u16::MAX])],
            ),
        ),
        ("option-id", some(u32s(&[u32::MAX]))),
    ] {
        assert_eq!(g.call(name, v.clone()), v, "{name}");
    }
    let args = Value::Tuple(vec![u16s(&[1, u16::MAX]), Value::S32(1)]);
    assert_eq!(g.call("u16-at", args), Value::U16(u16::MAX));
}

const SHAPES: &str = r#"
(record point (x s32) (label string))
(variant shape
  (empty)
  (circle f64)
  (mixed s32 u64 string f32 u16 s64)
  (at point)
  (many (list string) (option s64) (tuple s32 string)))
(variant tree (leaf s64) (node (list tree)) (named string tree))
(record holder (first shape) (n u64) (second shape))
(export (fn shape-id ((s shape)) shape s))
(export (fn tree-id ((t tree)) tree t))
(export (fn list-id ((s (list shape))) (list shape) s))
(export (fn option-id ((s (option shape))) (option shape) s))
(export (fn result-id ((s (result shape tree))) (result shape tree) s))
(export (fn tuple-id ((s (tuple shape s32 tree))) (tuple shape s32 tree) s))
(export (fn holder-id ((h holder)) holder h))
(export (fn second ((a s32) (s shape) (t tree)) shape s))
(export (fn make ((n s32)) shape
  (if (i32.eq n 0) (empty) (circle 1.5))))
(export (fn makes () (list shape)
  (list-push (list-push (list-new shape) (empty)) (at (point 3 "p")))))
(export (fn tag ((s shape)) s32
  (match s
    ((empty) 0)
    ((circle r) 1)
    ((mixed a b c d e f) (i32.add a (string-len c)))
    ((at p) (point.x p))
    ((many xs o t) (list-len xs)))))
"#;

fn shapes() -> Vec<Value> {
    let strings = list(
        ValueType::String,
        vec![Value::String("a".into()), Value::String("λ".into())],
    );
    let point = record(
        "point",
        vec![("x", Value::S32(3)), ("label", Value::String("p".into()))],
    );
    vec![
        case("shape", "empty", 0, vec![]),
        case("shape", "circle", 1, vec![Value::F64(-1.5e300)]),
        case(
            "shape",
            "mixed",
            2,
            vec![
                Value::S32(40),
                Value::U64(u64::MAX - 1),
                Value::String("hi".into()),
                Value::F32(0.5),
                Value::U16(u16::MAX),
                Value::S64(i64::MIN),
            ],
        ),
        case("shape", "at", 3, vec![point]),
        case(
            "shape",
            "many",
            4,
            vec![
                strings,
                some(Value::S64(1 << 40)),
                Value::Tuple(vec![Value::S32(1), Value::String("t".into())]),
            ],
        ),
    ]
}

fn tree() -> Value {
    let leaf = |n| case("tree", "leaf", 0, vec![Value::S64(n)]);
    let node = |kids| {
        case(
            "tree",
            "node",
            1,
            vec![list(ValueType::Variant("tree".into()), kids)],
        )
    };
    let named = |s: &str, t| case("tree", "named", 2, vec![Value::String(s.into()), t]);
    node(vec![
        leaf(1),
        node(vec![]),
        named("x", node(vec![leaf(i64::MAX), leaf(-1)])),
        leaf(2),
    ])
}

#[test]
fn test_variants_round_trip_through_exports() {
    let mut g = guest("shapes", SHAPES);
    let shape_type = || ValueType::Variant("shape".into());
    let tree_type = || ValueType::Variant("tree".into());
    for s in shapes() {
        assert_eq!(g.call("shape-id", s.clone()), s);
        assert_eq!(g.call("option-id", some(s.clone())), some(s.clone()));
        let ok = result(shape_type(), tree_type(), Ok(s.clone()));
        assert_eq!(g.call("result-id", ok.clone()), ok);
        let t = Value::Tuple(vec![s.clone(), Value::S32(9), tree()]);
        assert_eq!(g.call("tuple-id", Value::Tuple(vec![t.clone()])), t);
        let h = record(
            "holder",
            vec![
                ("first", s.clone()),
                ("n", Value::U64(u64::MAX)),
                ("second", shapes()[2].clone()),
            ],
        );
        assert_eq!(g.call("holder-id", h.clone()), h);
        let args = Value::Tuple(vec![Value::S32(1), s.clone(), tree()]);
        assert_eq!(g.call("second", args), s);
    }
    let err = result(shape_type(), tree_type(), Err(tree()));
    assert_eq!(g.call("result-id", err.clone()), err);
    let none = Value::Option {
        inner_type: shape_type(),
        value: None,
    };
    assert_eq!(g.call("option-id", none.clone()), none);
    assert_eq!(g.call("tree-id", tree()), tree());
    for v in [list(shape_type(), vec![]), list(shape_type(), shapes())] {
        assert_eq!(g.call("list-id", v.clone()), v);
    }
}

// Built by the program rather than echoed, and read by it once decoded.
#[test]
fn test_variants_are_built_and_matched_by_exports() {
    let mut g = guest("built", SHAPES);
    let all = shapes();
    assert_eq!(g.call("make", Value::S32(0)), all[0]);
    assert_eq!(
        g.call("make", Value::S32(1)),
        case("shape", "circle", 1, vec![Value::F64(1.5)])
    );
    assert_eq!(
        g.call("makes", unit()),
        list(
            ValueType::Variant("shape".into()),
            vec![all[0].clone(), all[3].clone()]
        )
    );
    let tags: Vec<Value> = all.iter().map(|s| g.call("tag", s.clone())).collect();
    assert_eq!(tags, [0, 1, 42, 3, 2].map(Value::S32));
}

#[test]
fn test_variant_return_example_decodes() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let source = std::fs::read_to_string(root.join("examples/variant-return-test.wisp")).unwrap();
    let mut g = guest("example", &source);
    assert_eq!(
        g.call("make-circle", unit()),
        case("shape", "circle", 0, vec![Value::S32(10)])
    );
    assert_eq!(
        g.call("make-square", unit()),
        case("shape", "square", 1, vec![Value::S32(20)])
    );
}

// A recursive variant nests as deep as its value: each level here keeps a frame
// on the codec's 4 KB stack of saved locals, which 400 levels overrun.
#[test]
fn test_deep_recursive_variant_round_trips() {
    let mut g = guest(
        "deep",
        r#"
(variant chain (end) (link (tuple s32 string chain)))
(fn grow ((n s32) (c chain)) chain
  (if (i32.eq n 0) c (grow (i32.sub n 1) (link (tuple n "k" c)))))
(export (fn chain-of ((n s32)) chain (grow n (end))))
(export (fn chain-id ((c chain)) chain c))
(export (fn text () string "static data is intact"))
"#,
    );
    let chain = |n: i32| {
        (1..=n).rev().fold(case("chain", "end", 0, vec![]), |c, i| {
            let link = Value::Tuple(vec![Value::S32(i), Value::String("k".into()), c]);
            case("chain", "link", 1, vec![link])
        })
    };
    assert_eq!(g.call("chain-of", Value::S32(400)), chain(400));
    // twice: the codec stack is back where it was
    assert_eq!(g.call("chain-of", Value::S32(400)), chain(400));
    assert_eq!(g.call("chain-id", chain(200)), chain(200));
    assert_eq!(
        g.call("text", unit()),
        Value::String("static data is intact".into())
    );
}

// The types the README names, each through an export's parameter and result.
#[test]
fn test_every_readme_type_round_trips() {
    let types: Vec<(&str, Value)> = vec![
        ("s32", Value::S32(i32::MIN)),
        ("s64", Value::S64(i64::MIN)),
        ("f32", Value::F32(1.5)),
        ("f64", Value::F64(-2.5e300)),
        ("u8", Value::U8(255)),
        ("u16", Value::U16(u16::MAX)),
        ("u32", Value::U32(u32::MAX)),
        ("u64", Value::U64(u64::MAX)),
        ("bool", Value::Bool(true)),
        ("string", Value::String("λ".into())),
        (
            "point",
            record("point", vec![("x", Value::S32(1)), ("y", Value::U64(2))]),
        ),
        ("pick", case("pick", "one", 1, vec![Value::U64(1 << 40)])),
    ];
    let mut source =
        String::from("(record point (x s32) (y u64))\n(variant pick (none-of) (one u64))\n");
    let mut calls = Vec::new();
    for (i, (ty, v)) in types.iter().enumerate() {
        let t = v.infer_type();
        let wrapped = [
            (ty.to_string(), v.clone()),
            (
                format!("(list {ty})"),
                list(t.clone(), vec![v.clone(), v.clone()]),
            ),
            (format!("(option {ty})"), some(v.clone())),
            (
                format!("(result {ty} string)"),
                result(t.clone(), ValueType::String, Ok(v.clone())),
            ),
            (
                format!("(result s32 {ty})"),
                result(ValueType::S32, t, Err(v.clone())),
            ),
            (
                format!("(tuple {ty} s32 {ty})"),
                Value::Tuple(vec![v.clone(), Value::S32(3), v.clone()]),
            ),
        ];
        for (j, (ty, v)) in wrapped.into_iter().enumerate() {
            let name = format!("id-{i}-{j}");
            source.push_str(&format!("(export (fn {name} ((v {ty})) {ty} v))\n"));
            calls.push((name, ty, v));
        }
    }
    let mut g = guest("readme", &source);
    for (name, ty, v) in calls {
        // an only tuple comes in the argument tuple; any other value may come bare
        let input = match &v {
            Value::Tuple(_) => Value::Tuple(vec![v.clone()]),
            _ => v.clone(),
        };
        assert_eq!(g.call(&name, input), v, "{ty}");
    }
}

#[test]
fn test_types_without_a_codec_are_refused() {
    for (name, source, why) in [
        (
            "any-in-option",
            "(export (fn f ((x (option any))) s32 0))",
            "`any`",
        ),
        (
            "any-among-params",
            "(export (fn f ((n s32) (x any)) s32 0))",
            "`any`",
        ),
        (
            "any-in-variant",
            "(variant v (a any))\n(export (fn f ((x v)) s32 0))",
            "`any`",
        ),
        (
            "borrowed-param",
            "(resource door)\n(export (fn f ((d (borrow door))) s32 0))",
            "resource",
        ),
        (
            "record-loop-in-variant",
            "(record knot (kids (list knot)))\n(variant v (a knot))\n(export (fn f ((x v)) s32 0))",
            "knot contains itself",
        ),
        (
            "any-in-import",
            "(import host put ((x (option any))) s32)\n(export (fn f ((x any)) s32 (put (some any x))))",
            "import 'put'",
        ),
    ] {
        let err = compile(name, source).expect_err(name);
        assert!(err.contains(why), "{name}: {err}");
    }
    // an import only raw-invoke reaches keeps its declared type, for the metadata
    compile(
        "any-in-unused-import",
        "(import host put ((x (option any))) s32)\n(export (fn f () s32 0))",
    )
    .unwrap();
}

// The import wrappers share the codec: a variant and a u64 go out and come back.
#[test]
fn test_variants_round_trip_through_imports() {
    let source = format!(
        "{SHAPES}
(import host echo ((s shape)) shape)
(import host pick ((n u64) (s shape) (t tree)) (result shape tree))
(export (fn out-and-back ((s shape)) shape (echo s)))
(export (fn picked ((n u64) (s shape) (t tree)) (result shape tree) (pick n s t)))"
    );
    let wasm = compile("imports", &source).unwrap();
    let engine = cgrf_guest::engine();
    let module = Module::from_file(&engine, wasm).unwrap();
    let mut linker: Linker<()> = Linker::new(&engine);
    // echo answers its argument; pick answers (ok s) for n = u64::MAX, else (err t)
    host(&mut linker, "echo", |v| v);
    host(&mut linker, "pick", |v| {
        let Value::Tuple(mut args) = v else {
            panic!("{v:?}")
        };
        let (t, s) = (args.pop().unwrap(), args.pop().unwrap());
        let value = if args[0] == Value::U64(u64::MAX) {
            Ok(s)
        } else {
            Err(t)
        };
        result(
            ValueType::Variant("shape".into()),
            ValueType::Variant("tree".into()),
            value,
        )
    });
    let mut store = Store::new(&engine, ());
    let instance = linker.instantiate(&mut store, &module).unwrap();
    let mut g = Guest::from_instance(store, instance);
    for s in shapes() {
        assert_eq!(g.call("out-and-back", s.clone()), s);
        let args = |n| Value::Tuple(vec![Value::U64(n), s.clone(), tree()]);
        let Value::Result { value: Ok(ok), .. } = g.call("picked", args(u64::MAX)) else {
            panic!()
        };
        assert_eq!(*ok, s);
        let Value::Result {
            value: Err(err), ..
        } = g.call("picked", args(1))
        else {
            panic!()
        };
        assert_eq!(*err, tree());
    }
}

/// A host function `host.<name>` answering `f` of its argument, in a buffer from
/// the guest's own allocator (status 1).
fn host(linker: &mut Linker<()>, name: &'static str, f: fn(Value) -> Value) {
    linker
        .func_wrap(
            "host",
            name,
            move |mut caller: Caller<'_, ()>, ptr: i32, len: i32, out_ptr: i32, out_len: i32| {
                let memory: Memory = caller.get_export("memory").unwrap().into_memory().unwrap();
                let input = memory.data(&caller)[ptr as usize..(ptr + len) as usize].to_vec();
                let reply = pack::encode(&f(pack::decode(&input).unwrap())).unwrap();
                let alloc = caller
                    .get_export("__pack_alloc")
                    .unwrap()
                    .into_func()
                    .unwrap()
                    .typed::<i32, i32>(&caller)
                    .unwrap();
                let at = alloc.call(&mut caller, reply.len() as i32).unwrap();
                memory.write(&mut caller, at as usize, &reply).unwrap();
                for (slot, v) in [(out_ptr, at), (out_len, reply.len() as i32)] {
                    memory
                        .write(&mut caller, slot as usize, &v.to_le_bytes())
                        .unwrap();
                }
                1
            },
        )
        .unwrap();
}
