//! `marshal` (interpreter value -> Pack dynamic `any`) written in Wisp over the
//! `any` byte-view primitives. Each export builds a value of one interpreter type
//! and marshals it; the host checks the resulting dynamic value. Note S64/F64/F32
//! nodes are built with NO per-type compiler builtin — pure Wisp over A′.

use std::path::PathBuf;
use std::sync::OnceLock;

use granite::compiler::{self, EmitOptions};
use pack::abi::{Value, ValueType};
use wasmtime::{Caller, Config, Engine, Instance, Linker, Memory, Module, Store};

fn package() -> &'static PathBuf {
    static PACKAGE: OnceLock<PathBuf> = OnceLock::new();
    PACKAGE.get_or_init(|| {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        let out = root.join(format!(
            "target/marshal-tests/{}/marshal",
            std::process::id()
        ));
        // The fixture includes the full evaluator; compiling it recurses per
        // expression node and exceeds the default 2 MiB test stack, so run the
        // compile on a large stack (as the codegen/self_hosted tests do).
        std::thread::scope(|s| {
            std::thread::Builder::new()
                .stack_size(1 << 30)
                .spawn_scoped(s, || {
                    compiler::compile(
                        &root.join("tests/fixtures/marshal.wisp"),
                        &out,
                        EmitOptions::default(),
                    )
                    .unwrap()
                    .wasm
                })
                .expect("spawn big-stack compile thread")
                .join()
                .expect("big-stack compile thread panicked")
        })
    })
}

/// What an ntwk node's `list` answers, in short: a page of stored events inside `ok`.
fn node_page() -> Value {
    let record = |name: &str, fields: Vec<(&str, Value)>| Value::Record {
        type_name: name.into(),
        fields: fields.into_iter().map(|(n, v)| (n.into(), v)).collect(),
    };
    let core = record(
        "event-core",
        vec![
            ("id", Value::String("e1".into())),
            ("author", Value::String("ann".into())),
        ],
    );
    let stored = record("stored", vec![("pos", Value::U64(7)), ("core", core)]);
    let page = record("page", vec![("first", stored), ("more", Value::Bool(true))]);
    Value::Result {
        ok_type: page.infer_type(),
        err_type: ValueType::String,
        value: Ok(Box::new(page)),
    }
}

struct Guest {
    store: Store<()>,
    instance: Instance,
    memory: Memory,
}

/// Register a mock `theater:simple/rpc` verb that returns `value` (CGRF-encoded).
fn mock_rpc(linker: &mut Linker<()>, name: &'static str, value: Value) {
    mock_import(linker, "theater:simple/rpc", name, value);
}

/// Register a mock host import on any interface that returns `value` (CGRF). Used
/// for both the typed `rpc` verbs and the raw-CGRF capabilities (e.g. `store`):
/// at the wire level every import is the same CGRF in / CGRF out, so one mock fits.
fn mock_import(linker: &mut Linker<()>, module: &'static str, name: &'static str, value: Value) {
    let reply = pack::encode(&value).unwrap();
    linker
        .func_wrap(
            module,
            name,
            move |mut caller: Caller<'_, ()>,
                  _: i32,
                  _: i32,
                  out_ptr_ptr: i32,
                  out_len_ptr: i32|
                  -> i32 {
                let alloc = caller
                    .get_export("__pack_alloc")
                    .unwrap()
                    .into_func()
                    .unwrap();
                let ptr = alloc
                    .typed::<i32, i32>(&caller)
                    .unwrap()
                    .call(&mut caller, reply.len() as i32)
                    .unwrap();
                let mem = caller.get_export("memory").unwrap().into_memory().unwrap();
                mem.write(&mut caller, ptr as usize, &reply).unwrap();
                mem.write(&mut caller, out_ptr_ptr as usize, &ptr.to_le_bytes())
                    .unwrap();
                mem.write(
                    &mut caller,
                    out_len_ptr as usize,
                    &(reply.len() as i32).to_le_bytes(),
                )
                .unwrap();
                0
            },
        )
        .unwrap();
}

// Compiled once per test binary; each Guest gets its own Store and instance.
fn module() -> &'static Module {
    static MODULE: OnceLock<Module> = OnceLock::new();
    MODULE.get_or_init(|| {
        let mut config = Config::new();
        config.wasm_tail_call(true);
        let engine = Engine::new(&config).unwrap();
        Module::from_file(&engine, package()).unwrap()
    })
}

impl Guest {
    fn new() -> Self {
        Self::described(Value::Record {
            type_name: "actor-desc".into(),
            fields: vec![
                ("name".into(), Value::String("counter".into())),
                ("alive".into(), Value::Bool(true)),
            ],
        })
    }

    /// A guest whose host answers `description` when asked to describe an actor.
    fn described(description: Value) -> Self {
        let module = module();
        let engine = module.engine();
        let mut store = Store::new(engine, ());
        // The codec now lives in the full interpreter, which imports wisp-source
        // for `(include ...)`. The marshal tests never trigger includes, so these
        // are unreachable stubs that only need to exist to satisfy linking.
        let mut linker = Linker::new(engine);
        for name in ["resolve-path", "read-source"] {
            linker
                .func_wrap(
                    "wisp-source",
                    name,
                    |_c: Caller<'_, ()>, _: i32, _: i32, _: i32, _: i32| -> i32 { -1 },
                )
                .unwrap();
        }
        // Mock Theater rpc verbs returning canned dynamic values, so the REPL
        // verbs exercise the full host-dispatch loop.
        mock_rpc(&mut linker, "describe", description);
        mock_rpc(
            &mut linker,
            "exports",
            Value::List {
                elem_type: ValueType::String,
                items: vec![
                    Value::String("theater:simple/actor".into()),
                    Value::String("theater:simple/counter".into()),
                ],
            },
        );
        mock_rpc(&mut linker, "implements", Value::Bool(true));
        mock_rpc(&mut linker, "call", node_page());
        // store.new via the raw-CGRF convention: the guest calls the raw import with
        // a marshalled empty-tuple blob and unmarshals the returned result<string,
        // string>. Mock it so the `(store-new)` verb exercises the whole raw path.
        mock_import(
            &mut linker,
            "theater:simple/store",
            "new",
            Value::Result {
                ok_type: ValueType::String,
                err_type: ValueType::String,
                value: Ok(Box::new(Value::String("store-abc123".into()))),
            },
        );
        // store.exists -> result<bool, string> and calculate-total-size ->
        // result<u64, string>: exercise the now-first-class bool/u64 compiler types
        // through the raw-CGRF path (declared with real typed signatures; bridged by
        // the codec). Mocks ignore their input.
        mock_import(
            &mut linker,
            "theater:simple/store",
            "exists",
            Value::Result {
                ok_type: ValueType::Bool,
                err_type: ValueType::String,
                value: Ok(Box::new(Value::Bool(false))),
            },
        );
        mock_import(
            &mut linker,
            "theater:simple/store",
            "calculate-total-size",
            Value::Result {
                ok_type: ValueType::U64,
                err_type: ValueType::String,
                value: Ok(Box::new(Value::U64(0))),
            },
        );
        // runtime.list-actors -> result<list<actor-info>, runtime-error>: the named
        // types (record actor-info, variant runtime-error) are declared in Wisp and
        // registered as pack typedefs so the interface hash matches Theater; here we
        // check the record list decodes to inspectable values through the codec.
        mock_import(
            &mut linker,
            "theater:simple/runtime",
            "list-actors",
            Value::Result {
                ok_type: ValueType::List(Box::new(ValueType::Record("actor-info".into()))),
                err_type: ValueType::Record("runtime-error".into()),
                value: Ok(Box::new(Value::List {
                    elem_type: ValueType::Record("actor-info".into()),
                    items: vec![Value::Record {
                        type_name: "actor-info".into(),
                        fields: vec![
                            ("id".into(), Value::String("actor-1".into())),
                            ("name".into(), Value::String("counter".into())),
                            (
                                "parent-id".into(),
                                Value::Option {
                                    inner_type: ValueType::String,
                                    value: None,
                                },
                            ),
                        ],
                    }],
                })),
            },
        );
        // More runtime verbs: get-actor-manifest (result<string>) and
        // get-actor-state (result<option<list<u8>>>). The mock replies immediately,
        // so these exercise the verb dispatch + codec without the self-query
        // reentrancy that deadlocks a live (actor-state (self)).
        mock_import(
            &mut linker,
            "theater:simple/runtime",
            "get-actor-manifest",
            Value::Result {
                ok_type: ValueType::String,
                err_type: ValueType::Record("runtime-error".into()),
                value: Ok(Box::new(Value::String("name = \"demo\"".into()))),
            },
        );
        mock_import(
            &mut linker,
            "theater:simple/runtime",
            "get-actor-state",
            Value::Result {
                ok_type: ValueType::Option(Box::new(ValueType::List(Box::new(ValueType::U8)))),
                err_type: ValueType::Record("runtime-error".into()),
                value: Ok(Box::new(Value::Option {
                    inner_type: ValueType::List(Box::new(ValueType::U8)),
                    value: Some(Box::new(Value::List {
                        elem_type: ValueType::U8,
                        items: vec![Value::U8(1), Value::U8(2), Value::U8(3)],
                    })),
                })),
            },
        );
        // store.store (writer) -> result<string,string>: mock ignores the list<u8>
        // args (the blob is validated directly by m-strbytes), isolating the guest
        // result path for the (store-put ...) verb.
        mock_import(
            &mut linker,
            "theater:simple/store",
            "store",
            Value::Result {
                ok_type: ValueType::String,
                err_type: ValueType::String,
                value: Ok(Box::new(Value::String("deadbeefhash".into()))),
            },
        );
        // filesystem.exists -> result<bool, filesystem-error>. Its bare name
        // collides with store.exists; both must dispatch to their own interface
        // (proof of the interface-qualified raw symbols). err type is a named
        // variant, exercising the structural-hash typedef registration too.
        mock_import(
            &mut linker,
            "theater:simple/filesystem",
            "exists",
            Value::Result {
                ok_type: ValueType::Bool,
                err_type: ValueType::Record("filesystem-error".into()),
                value: Ok(Box::new(Value::Bool(true))),
            },
        );
        // http-client.request -> result<http-response, string>. The response is a
        // record with a u16 status and a nested list<http-header>; the verb decodes
        // it via register-on-arrival. (The mock ignores the request record arg,
        // which m-http-req validates separately.)
        mock_import(
            &mut linker,
            "theater:simple/http-client",
            "request",
            Value::Result {
                ok_type: ValueType::Record("http-response".into()),
                err_type: ValueType::String,
                value: Ok(Box::new(Value::Record {
                    type_name: "http-response".into(),
                    fields: vec![
                        ("status".into(), Value::U16(200)),
                        (
                            "headers".into(),
                            Value::List {
                                elem_type: ValueType::Record("http-header".into()),
                                items: vec![Value::Record {
                                    type_name: "http-header".into(),
                                    fields: vec![
                                        ("name".into(), Value::String("content-type".into())),
                                        ("value".into(), Value::String("text/html".into())),
                                    ],
                                }],
                            },
                        ),
                        (
                            "body".into(),
                            Value::Option {
                                inner_type: ValueType::List(Box::new(ValueType::U8)),
                                value: None,
                            },
                        ),
                    ],
                })),
            },
        );
        // self.self -> the actor's own id. The exports/implements/call/actor-state
        // guards call (self) to reject self-targeted RPC; mock it with an id
        // distinct from the "actor-1" these tests target, so the guard stays inert.
        mock_import(
            &mut linker,
            "theater:simple/self",
            "self",
            Value::String("repl-self".into()),
        );
        // wisp-events.event-recorded: each firing tells the host its seq (unit reply).
        mock_import(
            &mut linker,
            "wisp-events",
            "event-recorded",
            Value::Tuple(vec![]),
        );
        // wisp-chain: the daemon's chain recorder; not exercised here.
        for name in ["watch", "unwatch", "head", "tail", "verify"] {
            mock_import(
                &mut linker,
                "wisp-chain",
                name,
                Value::String("chain not exercised".into()),
            );
        }
        for name in [
            "sha256",
            "key-new",
            "key-public",
            "key-list",
            "sign",
            "verify",
            "p256-key-new",
            "p256-public",
            "vapid-header",
            "webpush-encrypt",
            "x25519-key-new",
            "x25519-public",
            "seal",
            "open",
            "scrypt-hash",
            "scrypt-check",
            "random-bytes",
            "hmac-sha1",
            "hmac-sha256",
        ] {
            mock_import(
                &mut linker,
                "wisp-crypto",
                name,
                Value::String("crypto not exercised".into()),
            );
        }
        // Any other host import the evaluator declares (store.get/...) traps.
        linker.define_unknown_imports_as_traps(module).unwrap();
        let instance = linker.instantiate(&mut store, module).unwrap();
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

    fn call(&mut self, name: &str, input: Value) -> Value {
        let input = pack::encode(&input).unwrap();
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
        let mut ptr_len = [0u8; 8];
        self.memory
            .read(&self.store, slots as usize, &mut ptr_len)
            .unwrap();
        let out = u32::from_le_bytes(ptr_len[..4].try_into().unwrap()) as usize;
        let len = u32::from_le_bytes(ptr_len[4..].try_into().unwrap()) as usize;
        let mut bytes = vec![0; len];
        self.memory.read(&self.store, out, &mut bytes).unwrap();
        pack::decode(&bytes).unwrap()
    }
}

#[test]
fn test_marshal_bool() {
    let mut g = Guest::new();
    assert_eq!(g.call("m-bool", Value::S32(1)), Value::Bool(true));
    assert_eq!(g.call("m-bool", Value::S32(0)), Value::Bool(false));
}

#[test]
fn test_marshal_scalars() {
    let mut g = Guest::new();
    assert_eq!(g.call("m-int", Value::S32(42)), Value::S32(42));
    assert_eq!(g.call("m-int", Value::S32(-7)), Value::S32(-7));
    assert_eq!(g.call("m-wide", Value::S64(i64::MIN)), Value::S64(i64::MIN));
    assert_eq!(g.call("m-double", Value::F64(3.5)), Value::F64(3.5));
    assert_eq!(
        g.call("m-text", Value::String("héllo λ".into())),
        Value::String("héllo λ".into())
    );
}

#[test]
fn test_marshal_tuples() {
    let mut g = Guest::new();
    // A sequence marshals to a positional Tuple (children emitted first, then the
    // Tuple node referencing their indices).
    assert_eq!(
        g.call("m-pair", Value::Tuple(vec![Value::S32(7), Value::S32(9)])),
        Value::Tuple(vec![Value::S32(7), Value::S32(9)])
    );
    assert_eq!(
        g.call(
            "m-mixed",
            Value::Tuple(vec![Value::S32(5), Value::String("hi".into())])
        ),
        Value::Tuple(vec![Value::S32(5), Value::String("hi".into())])
    );
    // Nested tuple: exercises recursive node/index assignment.
    assert_eq!(
        g.call(
            "m-nested",
            Value::Tuple(vec![Value::S32(1), Value::S32(2), Value::S32(3)])
        ),
        Value::Tuple(vec![
            Value::S32(1),
            Value::Tuple(vec![Value::S32(2), Value::S32(3)]),
        ])
    );
}

#[test]
fn test_marshal_u64() {
    let mut g = Guest::new();
    // Stored over s64 bits; the host reads them back as an unsigned u64 — including
    // the all-ones pattern (S64(-1) bits == u64::MAX), exercising unsigned handling.
    assert_eq!(g.call("m-u64", Value::S64(11)), Value::U64(11));
    assert_eq!(g.call("m-u64", Value::S64(-1)), Value::U64(u64::MAX));
}

#[test]
fn test_unmarshal_roundtrips() {
    // u-remarshal = marshal . unmarshal. The host hands in a dynamic value, the
    // guest decodes it to an interp value and re-encodes it; identity proves
    // unmarshal (and marshal) preserve the value across every supported kind.
    let mut g = Guest::new();
    let cases = [
        Value::S32(42),
        Value::S32(-7),
        Value::S64(i64::MIN),
        Value::U64(u64::MAX),
        Value::Bool(true),
        Value::Bool(false),
        Value::U8(200),
        Value::String("héllo λ".into()),
        Value::String("".into()),
        Value::Tuple(vec![
            Value::S32(1),
            Value::String("x".into()),
            Value::Bool(true),
        ]),
        Value::Tuple(vec![
            Value::U64(9),
            Value::Tuple(vec![Value::Bool(false), Value::S32(-3)]),
        ]),
    ];
    for v in cases {
        assert_eq!(g.call("u-remarshal", v.clone()), v, "remarshal {v:?}");
    }
}

#[test]
fn test_unmarshal_option_result() {
    let mut g = Guest::new();
    let opt = |v: Option<Value>| Value::Option {
        inner_type: ValueType::S32,
        value: v.map(Box::new),
    };
    // option<s32>: some and none (none carries the inner type via its type-tag).
    assert_eq!(
        g.call("u-remarshal", opt(Some(Value::S32(7)))),
        opt(Some(Value::S32(7)))
    );
    assert_eq!(g.call("u-remarshal", opt(None)), opt(None));
    // result<string, string>: ok and err — the ubiquitous Theater return shape.
    let res = |r: Result<Value, Value>| Value::Result {
        ok_type: ValueType::String,
        err_type: ValueType::String,
        value: r.map(Box::new).map_err(Box::new),
    };
    assert_eq!(
        g.call("u-remarshal", res(Ok(Value::String("done".into())))),
        res(Ok(Value::String("done".into())))
    );
    assert_eq!(
        g.call("u-remarshal", res(Err(Value::String("nope".into())))),
        res(Err(Value::String("nope".into())))
    );
    // result<u64, string> ok, to vary the ok-type tag.
    let res2 = |r: Result<Value, Value>| Value::Result {
        ok_type: ValueType::U64,
        err_type: ValueType::String,
        value: r.map(Box::new).map_err(Box::new),
    };
    assert_eq!(
        g.call("u-remarshal", res2(Ok(Value::U64(42)))),
        res2(Ok(Value::U64(42)))
    );
}

#[test]
fn test_unmarshal_lists() {
    let mut g = Guest::new();
    // list<u8> encodes as an Array node (contiguous bytes) — the common byte buffer.
    let bytes = |items: Vec<u8>| Value::List {
        elem_type: ValueType::U8,
        items: items.into_iter().map(Value::U8).collect(),
    };
    assert_eq!(
        g.call("u-remarshal", bytes(vec![1, 2, 255])),
        bytes(vec![1, 2, 255])
    );
    assert_eq!(g.call("u-remarshal", bytes(vec![])), bytes(vec![]));
    // list<string> encodes as a List node with child String nodes.
    let strs = |items: Vec<&str>| Value::List {
        elem_type: ValueType::String,
        items: items.into_iter().map(|s| Value::String(s.into())).collect(),
    };
    assert_eq!(
        g.call("u-remarshal", strs(vec!["a", "λ", ""])),
        strs(vec!["a", "λ", ""])
    );
    assert_eq!(g.call("u-remarshal", strs(vec![])), strs(vec![]));
}

#[test]
fn test_unmarshal_record_register_on_arrival() {
    let mut g = Guest::new();
    // Initialise the session globals ($types, ...) — the codec registers foreign
    // record types there on arrival.
    g.call("evaluate", Value::String("".into()));

    let rec = |fields: Vec<(&str, Value)>| Value::Record {
        type_name: "item".into(),
        fields: fields
            .into_iter()
            .map(|(n, v)| (n.to_string(), v))
            .collect(),
    };
    // A record whose type the session never declared: unmarshal registers a
    // named-type from the wire (name + field names), builds an aggregate, and
    // marshal re-emits the Record by reading those field names back from $types.
    let v = rec(vec![
        ("id", Value::S32(1)),
        ("title", Value::String("ship the bridge".into())),
        ("done", Value::Bool(false)),
    ]);
    assert_eq!(g.call("u-remarshal", v.clone()), v);

    // On arrival the record's field accessors are published, so host-returned
    // records are readable in code, not just printable (F2). Referencing one
    // resolves to a field reader (arity error) rather than being unbound.
    assert_eq!(
        g.call("evaluate", Value::String("(item.id)".into())),
        Value::String("error: field access expects one argument".into())
    );

    // Seeing the same type again reuses the registration (name+shape identity);
    // and a nested record round-trips too.
    let nested = rec(vec![
        ("id", Value::S32(2)),
        ("title", Value::String("λ".into())),
        ("done", Value::Bool(true)),
    ]);
    assert_eq!(g.call("u-remarshal", nested.clone()), nested);
    let outer = Value::Record {
        type_name: "wrap".into(),
        fields: vec![
            ("inner".into(), v.clone()),
            ("ok".into(), Value::Bool(true)),
        ],
    };
    assert_eq!(g.call("u-remarshal", outer.clone()), outer);
}

#[test]
fn test_unmarshal_variant_open() {
    let mut g = Guest::new();
    // A variant value reveals only its active case + tag, so it unmarshals into a
    // self-contained `open-variant` (name/case/tag/payload inline) — the default
    // landing spot for any variant whose full type the session doesn't have.
    let var = |case: &str, tag: usize, payload: Vec<Value>| Value::Variant {
        type_name: "runtime-error".into(),
        case_name: case.into(),
        tag,
        payload,
    };
    // A payload-carrying case, preserving a non-zero tag.
    let e = var(
        "permission-denied",
        0,
        vec![Value::String("inspect".into())],
    );
    assert_eq!(g.call("u-remarshal", e.clone()), e);
    // A payloadless case with a higher tag — the tag must survive.
    let unavail = var("runtime-unavailable", 1, vec![]);
    assert_eq!(g.call("u-remarshal", unavail.clone()), unavail);
    // Nested payload (a variant carrying a variant).
    let nested = var(
        "spawn-failed",
        4,
        vec![var("bad-manifest", 0, vec![Value::String("x".into())])],
    );
    assert_eq!(g.call("u-remarshal", nested.clone()), nested);
}

#[test]
fn test_repl_describe_end_to_end() {
    // The full loop: REPL source -> eval -> `describe` builtin -> rpc.describe host
    // -> unmarshal the returned dynamic value (register-on-arrival) -> inspectable
    // Wisp value -> printed. The mock host returns a record; the REPL shows it.
    let mut g = Guest::new();
    let out = match g.call("evaluate", Value::String("(describe \"actor-1\")".into())) {
        Value::String(s) => s,
        other => panic!("expected string, got {other:?}"),
    };
    assert!(
        out.contains("actor-desc") && out.contains("counter") && out.contains("true"),
        "describe result not inspectable as expected: {out}"
    );
    // An arity error surfaces as an ordinary evaluator diagnostic, not a trap.
    let err = match g.call("evaluate", Value::String("(describe)".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(err.contains("describe expects"), "{err}");
}

#[test]
fn test_repl_exports_and_implements() {
    let mut g = Guest::new();
    // exports: string arg -> list<string> result, printed as an inspectable list.
    let out = match g.call("evaluate", Value::String("(exports \"actor-1\")".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(
        out.contains("theater:simple/actor") && out.contains("theater:simple/counter"),
        "exports: {out}"
    );
    // implements: two string args -> bool result.
    let out = match g.call(
        "evaluate",
        Value::String("(implements \"actor-1\" \"theater:simple/counter\")".into()),
    ) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert_eq!(out, "true", "implements: {out}");
    // Arity checks surface as ordinary diagnostics.
    let out = match g.call("evaluate", Value::String("(implements \"a\")".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(out.contains("implements expects"), "{out}");
}

#[test]
fn test_repl_store_new_raw_invoke() {
    // The raw-CGRF convention end to end: REPL source -> eval -> `store-new` verb
    // -> marshal an empty-tuple args blob -> `raw-invoke "new"` -> the raw store
    // import (mocked) -> unmarshal the returned result<string,string> -> inspectable
    // Wisp value. Proves a *typed* capability import bridged purely by the codec,
    // with no per-type decode glue in the compiler.
    let mut g = Guest::new();
    let out = match g.call("evaluate", Value::String("(store-new)".into())) {
        Value::String(s) => s,
        other => panic!("expected string, got {other:?}"),
    };
    // Faithful, un-unwrapped result (left as-is by design): the ok payload shows.
    assert!(
        out.contains("ok") && out.contains("store-abc123"),
        "store-new result not inspectable as expected: {out}"
    );
    // Arity error is an ordinary diagnostic, not a trap.
    let err = match g.call("evaluate", Value::String("(store-new \"x\")".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(err.contains("store-new expects"), "{err}");
}

#[test]
fn test_repl_store_bool_and_u64_results() {
    // bool and u64 are first-class compiler types: store.exists and
    // calculate-total-size are declared with their real `result<bool,_>` /
    // `result<u64,_>` signatures (so the interface hash matches Theater), called
    // via raw-invoke, and the codec bridges the scalar results faithfully.
    let mut g = Guest::new();
    let exists = match g.call(
        "evaluate",
        Value::String("(store-exists \"s\" \"ref\")".into()),
    ) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert_eq!(exists, "(ok false)", "store-exists");
    let size = match g.call("evaluate", Value::String("(store-size \"s\")".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(
        size.contains("u64") && size.contains("0u64"),
        "store-size: {size}"
    );
}

#[test]
fn test_repl_runtime_list_actors_named_types() {
    // The named-type path: runtime.list-actors is declared with `result<list<
    // actor-info>, runtime-error>`; the compiler registers those Wisp type
    // declarations as pack typedefs so the hash resolves structurally (matching
    // Theater). Here the mock returns one actor-info record; it must decode into
    // an inspectable value showing the record's fields.
    let mut g = Guest::new();
    let out = match g.call("evaluate", Value::String("(list-actors)".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(
        out.contains("ok")
            && out.contains("actor-info")
            && out.contains("actor-1")
            && out.contains("counter"),
        "list-actors did not decode as expected: {out}"
    );
}

#[test]
fn test_marshal_string_as_byte_list_args() {
    // The exact shape a writer sends: tuple(string, list<u8>). Decode it host-side
    // and confirm str->bytes produced a real list<u8> (packed Array) and the tuple
    // is well-formed. Regression for the element-template bug (a byte-value template
    // has symbol-name "" so it fell into a List node and pack rejected the blob).
    let mut g = Guest::new();
    let got = g.call("m-strbytes", Value::String("hi".into()));
    assert_eq!(
        got,
        Value::Tuple(vec![
            Value::String("id".into()),
            Value::List {
                elem_type: ValueType::U8,
                items: vec![Value::U8(b'h'), Value::U8(b'i')],
            },
        ]),
        "args blob did not decode to tuple(string, list<u8>): {got:?}"
    );
}

#[test]
fn test_marshal_byte_list_passthrough() {
    // str-to-bytes applied to an existing byte list must preserve the bytes (F5):
    // feeding its own output back through yields the same list<u8>, not an empty
    // one — so tcp-send can relay the bytes an on-data event just delivered.
    let mut g = Guest::new();
    let got = g.call("m-bytes-passthrough", Value::String("hi".into()));
    assert_eq!(
        got,
        Value::Tuple(vec![
            Value::String("id".into()),
            Value::List {
                elem_type: ValueType::U8,
                items: vec![Value::U8(b'h'), Value::U8(b'i')],
            },
        ]),
        "byte list was not passed through str-to-bytes intact: {got:?}"
    );
}

#[test]
fn test_repl_interface_qualified_collision() {
    // store.exists and filesystem.exists share a bare name but live in different
    // interfaces; the raw symbol is interface-qualified, so each REPL verb reaches
    // its own host import. store-exists (mock) -> false, fs-exists (mock) -> true.
    let mut g = Guest::new();
    let store = match g.call(
        "evaluate",
        Value::String("(store-exists \"s\" \"r\")".into()),
    ) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert_eq!(store, "(ok false)");
    let fs = match g.call("evaluate", Value::String("(fs-exists \"f\")".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert_eq!(fs, "(ok true)");
}

#[test]
fn test_marshal_container_spec_env_and_cmd() {
    // podman-run forwards env (list<tuple<string,string>>) and cmd (list<string>)
    // into the container-spec record. The host must decode a populated env tuple and
    // a cmd element — the plumbing an agent needs to receive its board URL etc.
    let mut g = Guest::new();
    // Init the session so mount-spec is registered in $types (mounts marshal via
    // the aggregate path, which reads the record schema from $types).
    g.call("evaluate", Value::String("".into()));
    let got = g.call(
        "m-container",
        Value::Tuple(vec![
            Value::String("localhost/agent:latest".into()),
            Value::String("agent-1".into()),
            Value::String("BOARD_URL".into()),
            Value::String("http://board".into()),
            Value::String("serve".into()),
            Value::String("/host/data".into()),
            Value::String("/data".into()),
        ]),
    );
    let Value::Record { type_name, fields } = got else {
        panic!("expected container-spec record, got {got:?}")
    };
    assert_eq!(type_name, "container-spec");
    let get = |n: &str| fields.iter().find(|(k, _)| k == n).map(|(_, v)| v);
    assert_eq!(
        get("image"),
        Some(&Value::String("localhost/agent:latest".into()))
    );
    assert_eq!(get("name"), Some(&Value::String("agent-1".into())));
    // env is a single tuple(BOARD_URL, http://board).
    assert_eq!(
        get("env"),
        Some(&Value::List {
            elem_type: ValueType::Tuple(vec![ValueType::String, ValueType::String]),
            items: vec![Value::Tuple(vec![
                Value::String("BOARD_URL".into()),
                Value::String("http://board".into()),
            ])],
        }),
        "env: {:?}",
        get("env")
    );
    // cmd carries the one element we passed.
    assert_eq!(
        get("cmd"),
        Some(&Value::List {
            elem_type: ValueType::String,
            items: vec![Value::String("serve".into())],
        }),
        "cmd: {:?}",
        get("cmd")
    );
    // mounts is a single mount-spec record {source, target, read-only=false}.
    assert_eq!(
        get("mounts"),
        Some(&Value::List {
            elem_type: ValueType::Record("mount-spec".into()),
            items: vec![Value::Record {
                type_name: "mount-spec".into(),
                fields: vec![
                    ("source".into(), Value::String("/host/data".into())),
                    ("target".into(), Value::String("/data".into())),
                    ("read-only".into(), Value::Bool(false)),
                ],
            }],
        }),
        "mounts: {:?}",
        get("mounts")
    );
}

#[test]
fn test_marshal_http_request_record_arg() {
    // The record-valued argument path: build an http-request record (empty headers,
    // none body) and marshal it; the host decodes it to a Record with the right
    // fields. The empty list<http-header> and option<list<u8>> carry their element/
    // inner type tags.
    let mut g = Guest::new();
    let got = g.call(
        "m-http-req",
        Value::Tuple(vec![
            Value::String("GET".into()),
            Value::String("https://example.com".into()),
        ]),
    );
    let Value::Record { type_name, fields } = got else {
        panic!("expected http-request record, got {got:?}")
    };
    assert_eq!(type_name, "http-request");
    let get = |n: &str| fields.iter().find(|(k, _)| k == n).map(|(_, v)| v);
    assert_eq!(get("method"), Some(&Value::String("GET".into())));
    assert_eq!(
        get("url"),
        Some(&Value::String("https://example.com".into()))
    );
    assert!(
        matches!(get("headers"), Some(Value::List { items, .. }) if items.is_empty()),
        "headers: {:?}",
        get("headers")
    );
    assert!(
        matches!(get("body"), Some(Value::Option { value: None, .. })),
        "body: {:?}",
        get("body")
    );
}

#[test]
fn test_repl_http_get_response_record() {
    // (http-get url) -> the verb builds+marshals the request record, calls the
    // mock, and unmarshals the http-response record (u16 status + nested
    // list<http-header>) to an inspectable value.
    let mut g = Guest::new();
    let out = match g.call(
        "evaluate",
        Value::String("(http-get \"https://example.com\")".into()),
    ) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(
        out.contains("ok")
            && out.contains("http-response")
            && out.contains("200")
            && out.contains("content-type"),
        "http-get response not decoded as expected: {out}"
    );
}

#[test]
fn test_repl_inbound_event_dispatch() {
    // The live-image inbound path: define on-tick in the session, fire a simulated
    // trigger (what the actor's handle-tick export does), and (poll-events) shows
    // the firing dispatched to the user's definition with its result.
    let mut g = Guest::new();
    assert_eq!(
        g.call(
            "evaluate",
            Value::String("(define on-tick (lambda (n) (string-append \"got \" n)))".into()),
        ),
        Value::String("#<closure>".into())
    );
    // No events buffered yet.
    assert_eq!(
        g.call("evaluate", Value::String("(poll-events)".into())),
        Value::String("()".into())
    );
    g.call("fire-tick", Value::String("beat".into()));
    g.call("fire-tick", Value::String("beat".into()));
    let out = match g.call("evaluate", Value::String("(poll-events)".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(
        out.matches("on-tick").count() == 2 && out.contains("got beat"),
        "poll-events did not show dispatched ticks: {out}"
    );
    // Drained.
    assert_eq!(
        g.call("evaluate", Value::String("(poll-events)".into())),
        Value::String("()".into())
    );
}

#[test]
fn test_repl_store_put_writer() {
    // (store-put id content): content string -> list<u8> via str->bytes, marshalled
    // as a tuple, result unmarshalled. Mock replies ok("deadbeefhash").
    let mut g = Guest::new();
    let out = match g.call(
        "evaluate",
        Value::String("(store-put \"s\" \"hi there\")".into()),
    ) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(
        out.contains("ok") && out.contains("deadbeefhash"),
        "store-put did not decode as expected: {out}"
    );
}

#[test]
fn test_repl_runtime_more_verbs() {
    // get-actor-manifest -> result<string>, and get-actor-state ->
    // result<option<list<u8>>> (the option-of-byte-buffer ok arm). Both decode to
    // inspectable values, confirming the extended runtime verbs dispatch + the
    // codec handles option<list<u8>> inside a result.
    let mut g = Guest::new();
    let man = match g.call("evaluate", Value::String("(actor-manifest \"a\")".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(
        man.contains("ok") && man.contains("demo"),
        "actor-manifest: {man}"
    );
    let state = match g.call("evaluate", Value::String("(actor-state \"a\")".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(
        state.contains("ok") && state.contains("some"),
        "actor-state: {state}"
    );
    // Arity errors stay ordinary diagnostics.
    let err = match g.call("evaluate", Value::String("(kill-actor)".into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    assert!(err.contains("kill-actor expects"), "{err}");
}

#[test]
fn test_unmarshal_compound_typed_roundtrips() {
    // These carry MULTI-BYTE type tags (write-type-tag's job): a result whose ok
    // type is list<string>, and a nested option<option<s32>>. Both directions.
    let mut g = Guest::new();
    let res = Value::Result {
        ok_type: ValueType::List(Box::new(ValueType::String)),
        err_type: ValueType::String,
        value: Ok(Box::new(Value::List {
            elem_type: ValueType::String,
            items: vec![Value::String("a".into()), Value::String("b".into())],
        })),
    };
    assert_eq!(g.call("u-remarshal", res.clone()), res);

    let opt = Value::Option {
        inner_type: ValueType::Option(Box::new(ValueType::S32)),
        value: Some(Box::new(Value::Option {
            inner_type: ValueType::S32,
            value: Some(Box::new(Value::S32(5))),
        })),
    };
    assert_eq!(g.call("u-remarshal", opt.clone()), opt);

    // result<string,string> err arm, and option<s32> none — still fine.
    let err = Value::Result {
        ok_type: ValueType::String,
        err_type: ValueType::String,
        value: Err(Box::new(Value::String("nope".into()))),
    };
    assert_eq!(g.call("u-remarshal", err.clone()), err);
}

/// A record a host answers is read by its fields everywhere in the session, whichever module
/// it first arrived in (t-e91826).
#[test]
fn test_host_record_accessors_reach_every_module() {
    let mut g = Guest::new();
    let eval = |g: &mut Guest, source: &str| match g.call("evaluate", Value::String(source.into()))
    {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    let arrives = |g: &mut Guest, name: &str, id: Value| {
        let v = Value::Record {
            type_name: name.into(),
            fields: vec![("id".into(), id)],
        };
        assert_eq!(g.call("u-remarshal", v.clone()), v);
    };
    // it arrives at top level, and a module reads it
    eval(&mut g, "");
    arrives(&mut g, "item", Value::S32(1));
    eval(
        &mut g,
        "(module reads (provide id-of) (define id-of (lambda (t) (item.id t))))",
    );
    eval(&mut g, "(require reads)");
    assert_eq!(
        eval(&mut g, "(id-of 1)"),
        "error: expected record item (in id-of, module reads)"
    );

    // it arrives in a module, and another module and the top level read it
    eval(
        &mut g,
        "(module asks (provide got) (define got (describe \"actor-1\")))",
    );
    eval(&mut g, "(require asks)");
    eval(
        &mut g,
        "(module names (provide name-of) (define name-of (lambda (d) (actor-desc.name d))))",
    );
    eval(&mut g, "(require names)");
    assert_eq!(eval(&mut g, "(name-of got)"), "\"counter\"");
    assert_eq!(eval(&mut g, "(actor-desc.name got)"), "\"counter\"");

    // a record a module declares is its own, until a host answers one like it
    eval(
        &mut g,
        "(module own (provide mine) (record thing (id u32)) (define mine (thing 5)))",
    );
    eval(&mut g, "(require own)");
    assert_eq!(
        eval(&mut g, "(thing.id mine)"),
        "error: unbound symbol: thing.id"
    );
    // and a u32 in it is the u32 it declares, whole
    arrives(&mut g, "thing", Value::U32(4_000_000_000));
    assert_eq!(eval(&mut g, "(thing.id mine)"), "5u32");

    // a name the session gives a meaning keeps it when a record arrives
    eval(&mut g, "(define part.id 7)");
    arrives(&mut g, "part", Value::S32(1));
    assert_eq!(eval(&mut g, "part.id"), "7");
    // and a field the record doesn't have is unbound, as ever
    assert_eq!(
        eval(&mut g, "(item.nope 1)"),
        "error: unbound symbol: item.nope"
    );
}

/// A host's record is taken apart where it is, inside `ok` or another record (t-43897d).
#[test]
fn test_host_records_match_inside_other_patterns() {
    let mut g = Guest::new();
    let mut eval = |source: &str| match g.call("evaluate", Value::String(source.into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    let defined = eval("(define r (call \"node\" \"list\"))");
    assert!(!defined.starts_with("error"), "{defined}");
    for (source, expected) in [
        (
            "(match r ((ok (page first more)) more) ((err e) 2))",
            "true",
        ),
        (
            "(match r ((ok (page (stored pos (event-core id author)) more)) (list pos id author)) ((err e) 2))",
            "(7u64 \"e1\" \"ann\")",
        ),
        (
            "(match r ((ok (page first)) first) ((err e) 2))",
            "error: wrong number of pattern bindings: (page first)",
        ),
    ] {
        assert_eq!(eval(source), expected, "{source}");
    }
}

/// A list of fixed-width numbers or bools is Pack's packed Array, both ways: Pack refuses a
/// List node of them, so none but `list<u8>` reached a host or another actor (t-16ed9b).
#[test]
fn test_fixed_width_lists_round_trip() {
    let mut g = Guest::new();
    let list = |elem_type: ValueType, items: Vec<Value>| Value::List { elem_type, items };
    let lists = [
        list(ValueType::S32, vec![Value::S32(-1), Value::S32(70_000)]),
        list(ValueType::S64, vec![Value::S64(-1), Value::S64(1 << 40)]),
        list(ValueType::U16, vec![Value::U16(1), Value::U16(65_535)]),
        list(ValueType::U32, vec![Value::U32(1), Value::U32(u32::MAX)]),
        list(ValueType::U64, vec![Value::U64(1), Value::U64(u64::MAX)]),
        list(ValueType::S8, vec![Value::S8(-1), Value::S8(127)]),
        list(ValueType::S16, vec![Value::S16(-1), Value::S16(300)]),
        list(ValueType::F32, vec![Value::F32(1.5), Value::F32(-2.0)]),
        list(ValueType::F64, vec![Value::F64(1.5), Value::F64(-2.0)]),
        list(ValueType::Bool, vec![Value::Bool(true), Value::Bool(false)]),
        list(ValueType::Char, vec![Value::Char('a'), Value::Char('é')]),
        list(ValueType::S64, vec![]),
        // more than the encode buffer starts with
        list(ValueType::S64, (0..5000).map(Value::S64).collect()),
    ];
    for v in lists {
        assert_eq!(g.call("u-remarshal", v.clone()), v);
        let nested = list(v.infer_type(), vec![v.clone(), v]);
        assert_eq!(g.call("u-remarshal", nested.clone()), nested);
    }
    let shown = g.call(
        "evaluate",
        Value::String(
            "(unmarshal (marshal (list-push (list-push (list-new s64) 1s64) -2s64)))".into(),
        ),
    );
    assert_eq!(shown, Value::String("#<list s64 (1s64 -2s64)>".into()));
}

/// A parameter whose type is an alias of a list takes a plain list as that list. Of two types
/// with one name, it is the one of the function's own interface, and an alias of itself ends.
#[test]
fn test_call_follows_type_aliases() {
    let record = |name: &str, fields: Vec<(&str, Value)>| Value::Record {
        type_name: name.into(),
        fields: fields.into_iter().map(|(n, v)| (n.into(), v)).collect(),
    };
    let text = |s: &str| Value::String(s.into());
    let list = |items: Vec<Value>| Value::List {
        elem_type: items.first().map_or(ValueType::String, Value::infer_type),
        items,
    };
    let variant = |type_name: &str, case: &str, tag: usize, payload: Vec<Value>| Value::Variant {
        type_name: type_name.into(),
        case_name: case.into(),
        tag,
        payload,
    };
    let scalar = |name: &str| variant("type-ref", "scalar", 0, vec![text(name)]);
    let list_of = |ty: Value| variant("type-ref", "list", 3, vec![ty]);
    let named = |name: &str| {
        let path = record(
            "type-path",
            vec![
                ("segments", list(vec![text(name)])),
                ("absolute", Value::Bool(false)),
            ],
        );
        variant("type-ref", "ref", 9, vec![path])
    };
    let alias = |name: &str, scope: &str, ty: Value| {
        record(
            "type-def",
            vec![
                ("name", text(name)),
                ("scope", text(scope)),
                ("type-params", list(vec![])),
                ("def", variant("type-def-body", "alias", 0, vec![ty])),
            ],
        )
    };
    let function = |name: &str, ty: Value| {
        record(
            "function",
            vec![
                ("name", text(&format!("a:b/c.{name}"))),
                ("interface", text("a:b/c")),
                (
                    "params",
                    list(vec![record(
                        "param",
                        vec![("name", text("xs")), ("type", ty)],
                    )]),
                ),
                ("results", list(vec![])),
                ("local-types", list(vec![])),
            ],
        )
    };
    let description = record(
        "actor-description",
        vec![
            (
                "exports",
                list(vec![
                    function("names", named("names")),
                    function("rows", list_of(named("names"))),
                    function("itself", named("itself")),
                ]),
            ),
            ("imports", list(vec![])),
            (
                "types",
                list(vec![
                    alias("names", "a:b/c", list_of(scalar("string"))),
                    alias("names", "x:y/z", list_of(scalar("bool"))),
                    alias("itself", "a:b/c", named("itself")),
                ]),
            ),
        ],
    );
    let mut g = Guest::described(Value::Result {
        ok_type: description.infer_type(),
        err_type: ValueType::String,
        value: Ok(Box::new(description)),
    });
    let mut eval = |source: &str| match g.call("evaluate", Value::String(source.into())) {
        Value::String(s) => s,
        other => panic!("{other:?}"),
    };
    // the host here answers any call, so what is refused shows the type an argument is given
    assert_eq!(
        eval("(call \"node\" \"a:b/c.names\" (list 1))"),
        "(err \"call: xs of a:b/c.names takes list<string>, and got s32 where string goes\")"
    );
    assert_eq!(
        eval("(call \"node\" \"a:b/c.rows\" (list (list true)))"),
        "(err \"call: xs of a:b/c.rows takes list<list<string>>, and got bool where string goes\")"
    );
    for source in [
        "(call \"node\" \"a:b/c.names\" (list \"a\"))",
        "(call \"node\" \"a:b/c.itself\" (list 1))",
    ] {
        assert!(eval(source).starts_with("(ok "), "{source}");
    }
}
