//! Preflight for Theater's engine/host-import boundary. This deliberately does
//! not claim actor lifecycle or chain replay coverage.
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::{Arc, Mutex};

use packr_core::abi::{Value, ValueType};
use packr_core::{HostImports, WasmEngine, call_with_value, host_fn};
use packr_wasmtime::{WasmtimeEngine, WasmtimeInstance};

fn source_result(result: Result<String, String>) -> Value {
    Value::Result {
        ok_type: ValueType::String,
        err_type: ValueType::String,
        value: result
            .map(|s| Box::new(Value::String(s)))
            .map_err(|s| Box::new(Value::String(s))),
    }
}

// Editable source files the read-file mock serves (path -> text), so a test can
// change a library between reads; consulted before the fixed greet module.
type Files = Arc<Mutex<HashMap<String, String>>>;

/// Stub every host import `wasm` declares that `imports` doesn't define, each
/// returning a string that names it, so a verb added to the interpreter can't
/// break these tests (it did twice: tcp set-read-timeout, then handler-types).
/// Test host only: the real daemon must keep failing instantiation on a
/// missing import, since that is what keeps a gated interface closed (lux).
fn stub_the_rest(mut imports: HostImports, wasm: &[u8]) -> HostImports {
    let defined: std::collections::HashSet<(String, String)> = imports
        .imports()
        .iter()
        .map(|import| (import.interface.clone(), import.function.clone()))
        .collect();
    for (interface, function) in function_imports(wasm) {
        // packr-wasmtime links pack:alloc itself
        if interface == "pack:alloc" || defined.contains(&(interface.clone(), function.clone())) {
            continue;
        }
        let text = format!("{interface}::{function} not exercised");
        imports.define(
            &interface,
            &function,
            host_fn(move |_input| {
                let text = text.clone();
                async move { Ok(Value::String(text)) }
            }),
        );
    }
    imports
}

/// The (module, name) of each function import in a wasm binary's import section.
fn function_imports(wasm: &[u8]) -> Vec<(String, String)> {
    fn leb(wasm: &[u8], at: &mut usize) -> usize {
        let (mut value, mut shift) = (0usize, 0);
        loop {
            let byte = wasm[*at];
            *at += 1;
            value |= ((byte & 0x7f) as usize) << shift;
            if byte & 0x80 == 0 {
                return value;
            }
            shift += 7;
        }
    }
    fn name(wasm: &[u8], at: &mut usize) -> String {
        let len = leb(wasm, at);
        let text = String::from_utf8_lossy(&wasm[*at..*at + len]).into_owned();
        *at += len;
        text
    }
    let mut found = Vec::new();
    let mut at = 8; // magic and version
    while at < wasm.len() {
        let id = wasm[at];
        at += 1;
        let size = leb(wasm, &mut at);
        let end = at + size;
        if id == 2 {
            for _ in 0..leb(wasm, &mut at) {
                let module = name(wasm, &mut at);
                let field = name(wasm, &mut at);
                match wasm[at] {
                    0x00 => {
                        at += 1;
                        leb(wasm, &mut at);
                        found.push((module, field));
                    }
                    0x01 => {
                        // table: reftype, then limits
                        at += 2;
                        let flags = leb(wasm, &mut at);
                        leb(wasm, &mut at);
                        if flags & 1 == 1 {
                            leb(wasm, &mut at);
                        }
                    }
                    0x02 => {
                        at += 1;
                        let flags = leb(wasm, &mut at);
                        leb(wasm, &mut at);
                        if flags & 1 == 1 {
                            leb(wasm, &mut at);
                        }
                    }
                    _ => at += 3, // global: valtype, mutability
                }
            }
            return found;
        }
        at = end;
    }
    found
}

fn imports(wasm: &[u8], calls: Arc<Mutex<Vec<String>>>, files: Files) -> HostImports {
    let mut imports = HostImports::new();
    // Clone before the read-source closure moves `calls`; the filesystem read-file
    // mock (what `require` loads through) logs its reads here too.
    let fs_calls = calls.clone();
    imports.define(
        "wisp-source",
        "resolve-path",
        host_fn(|input| async move {
            let Value::Tuple(args) = input else {
                panic!("resolve-path input: {input:?}")
            };
            let [Value::String(_base), Value::String(path)] = args.as_slice() else {
                panic!("resolve-path args: {args:?}")
            };
            Ok(source_result(if path == "library.wisp" {
                Ok("/bundle/library.wisp".into())
            } else {
                Err("source is not in the actor bundle".into())
            }))
        }),
    );
    imports.define(
        "wisp-source",
        "read-source",
        host_fn(move |input| {
            let calls = calls.clone();
            async move {
                let Value::String(path) = input else {
                    panic!("read-source input: {input:?}")
                };
                calls.lock().unwrap().push(path.clone());
                Ok(source_result(if path == "/bundle/library.wisp" {
                    Ok("(fn increment ((x s32)) s32 (i32.add x 1))".into())
                } else {
                    Err("source is not in the actor bundle".into())
                }))
            }
        }),
    );
    // The evaluator now imports the Theater rpc bridge (describe/exports/
    // implements). This preflight never evaluates them, so they only need to exist.
    for name in ["describe", "exports", "implements", "call"] {
        imports.define(
            "theater:simple/rpc",
            name,
            host_fn(|_input| async move { Ok(Value::String("rpc not exercised".into())) }),
        );
    }
    // self bridge (packr has no wildcard-trap; stub what the evaluator imports).
    imports.define(
        "theater:simple/self",
        "self",
        host_fn(|_input| async move { Ok(Value::String("self not exercised".into())) }),
    );
    imports.define(
        "theater:simple/self",
        "log",
        host_fn(|_input| async move { Ok(Value::Tuple(vec![])) }),
    );
    // store bridge — likewise only needs to exist; this preflight never calls it.
    for name in [
        "new",
        "get",
        "get-by-label",
        "list-labels",
        "exists",
        "calculate-total-size",
        "store",
        "label",
        "store-at-label",
    ] {
        imports.define(
            "theater:simple/store",
            name,
            host_fn(|_input| async move { Ok(Value::String("store not exercised".into())) }),
        );
    }
    // runtime bridge — likewise only needs to exist for this preflight.
    for name in [
        "spawn",
        "list-actors",
        "get-actor-status",
        "get-actor-state",
        "get-actor-manifest",
        "stop-actor",
        "kill-actor",
        "subscribe-to-spawns",
        "unsubscribe-from-spawns",
        "shutdown-runtime",
    ] {
        imports.define(
            "theater:simple/runtime",
            name,
            host_fn(|_input| async move { Ok(Value::String("runtime not exercised".into())) }),
        );
    }
    // message-server / assembler / timer — exist-only stubs for this preflight.
    for name in [
        "register",
        "send",
        "request",
        "list-outstanding-requests",
        "respond-to-request",
        "cancel-request",
        "open-channel",
        "send-on-channel",
        "close-channel",
    ] {
        imports.define(
            "theater:simple/message-server-host",
            name,
            host_fn(
                |_input| async move { Ok(Value::String("message-server not exercised".into())) },
            ),
        );
    }
    imports.define(
        "wisp:assembler/runtime",
        "wat-to-wasm",
        host_fn(|_input| async move { Ok(Value::String("assembler not exercised".into())) }),
    );
    for name in ["now", "set-interval", "clear-interval"] {
        imports.define(
            "theater:simple/timer",
            name,
            host_fn(|_input| async move { Ok(Value::String("timer not exercised".into())) }),
        );
    }
    {
        let files = files.clone();
        imports.define(
            "theater:simple/filesystem",
            "write-file-durable",
            host_fn(move |input| {
                let files = files.clone();
                async move {
                    let Value::Tuple(args) = input else {
                        panic!("expected write arguments")
                    };
                    let [Value::String(path), content] = args.as_slice() else {
                        panic!("write args: {args:?}")
                    };
                    let Value::List { items, .. } = content else {
                        panic!("expected bytes: {content:?}")
                    };
                    let bytes = items
                        .iter()
                        .map(|v| match v {
                            Value::U8(n) => *n,
                            _ => panic!("expected u8"),
                        })
                        .collect();
                    let mut files = files.lock().unwrap();
                    if path == "denied.wisp" {
                        return Ok(source_result(Err("denied".into())));
                    }
                    files.insert(path.clone(), String::from_utf8(bytes).unwrap());
                    Ok(source_result(Ok(String::new())))
                }
            }),
        );
    }
    // read-file is the capability `require` loads module source through. Serve a
    // greet module for "lib/greet.wisp" as ok(list<u8>); log the reads so the test
    // can assert load-once. Everything else is an exist-only stub.
    {
        let calls = fs_calls.clone();
        imports.define(
            "theater:simple/filesystem",
            "read-file",
            host_fn(move |input| {
                let calls = calls.clone();
                let files = files.clone();
                async move {
                    let Value::String(path) = input else {
                        panic!("read-file input: {input:?}")
                    };
                    calls.lock().unwrap().push(path.clone());
                    let bytes = |s: &str| Value::Result {
                        ok_type: ValueType::List(Box::new(ValueType::U8)),
                        err_type: ValueType::String,
                        value: Ok(Box::new(Value::List {
                            elem_type: ValueType::U8,
                            items: s.bytes().map(Value::U8).collect(),
                        })),
                    };
                    let edited = files.lock().unwrap().get(&path).cloned();
                    Ok(if let Some(text) = edited {
                        bytes(&text)
                    } else if path == "lib/greet.wisp" {
                        bytes("(module greet (provide greeting) (define greeting 7))")
                    } else {
                        Value::Result {
                            ok_type: ValueType::List(Box::new(ValueType::U8)),
                            err_type: ValueType::String,
                            value: Err(Box::new(Value::String("no such file".into()))),
                        }
                    })
                }
            }),
        );
    }
    for name in [
        "exists",
        "list-dir",
        "metadata",
        "write-file",
        "append-file",
        "delete-file",
        "create-dir",
        "remove-dir",
        "sync-file",
        "sync-dir",
        "rename",
    ] {
        imports.define(
            "theater:simple/filesystem",
            name,
            host_fn(|_input| async move { Ok(Value::String("filesystem not exercised".into())) }),
        );
    }
    for name in [
        "write-stdout",
        "write-stderr",
        "set-raw-mode",
        "get-size",
        "enable-input",
    ] {
        imports.define(
            "theater:simple/terminal",
            name,
            host_fn(|_input| async move { Ok(Value::String("terminal not exercised".into())) }),
        );
    }
    // request is the capability `require` fetches a URL library through. Serve a
    // netmod module as the response body (ok http-response, option body = some);
    // log the fetched url so the test can assert it went over the network.
    {
        let calls = fs_calls.clone();
        imports.define(
            "theater:simple/http-client",
            "request",
            host_fn(move |input| {
                let calls = calls.clone();
                async move {
                    let url = match &input {
                        Value::Record { fields, .. } => fields
                            .iter()
                            .find(|(n, _)| n == "url")
                            .and_then(|(_, v)| match v {
                                Value::String(s) => Some(s.clone()),
                                _ => None,
                            })
                            .unwrap_or_default(),
                        _ => String::new(),
                    };
                    calls.lock().unwrap().push(format!("GET {url}"));
                    let src = "(module netmod (provide answer) (define answer 42))";
                    Ok(Value::Result {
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
                                        items: vec![],
                                    },
                                ),
                                (
                                    "body".into(),
                                    Value::Option {
                                        inner_type: ValueType::List(Box::new(ValueType::U8)),
                                        value: Some(Box::new(Value::List {
                                            elem_type: ValueType::U8,
                                            items: src.bytes().map(Value::U8).collect(),
                                        })),
                                    },
                                ),
                            ],
                        })),
                    })
                }
            }),
        );
    }
    for name in [
        "connect",
        "listen",
        "activate",
        "set-active",
        "set-read-timeout",
        "transfer",
        "transfer-async",
        "peer-address",
        "is-tls",
        "peer-cert-sha256",
        "send",
        "receive",
        "close",
        "close-listener",
        "upgrade-to-tls-server",
        "upgrade-to-tls-client",
    ] {
        imports.define(
            "theater:simple/tcp",
            name,
            host_fn(|input| async move { Ok(Value::String(format!("tcp {input:?}"))) }),
        );
    }
    for name in [
        "bind",
        "close",
        "connect",
        "disconnect",
        "local-addr",
        "connected-peer",
        "send-to",
        "send",
        "recv-from",
        "set-active",
        "set-recv-timeout",
    ] {
        imports.define(
            "theater:simple/udp",
            name,
            host_fn(|_input| async move { Ok(Value::String("udp not exercised".into())) }),
        );
    }
    for name in [
        "spawn",
        "run",
        "write-stdin",
        "close-stdin",
        "read",
        "set-active",
        "resize",
        "signal",
        "kill",
        "status",
        "wait",
        "os-pid",
        "list",
        "close",
        "transfer",
    ] {
        imports.define(
            "theater:simple/process",
            name,
            host_fn(|_input| async move { Ok(Value::String("process not exercised".into())) }),
        );
    }
    for name in ["run", "stop", "rm", "list"] {
        imports.define(
            "theater:simple/podman",
            name,
            host_fn(|_input| async move { Ok(Value::String("podman not exercised".into())) }),
        );
    }
    for name in ["monitor", "unmonitor", "link", "unlink"] {
        imports.define(
            "theater:simple/lifecycle",
            name,
            host_fn(|_input| async move { Ok(Value::String("lifecycle not exercised".into())) }),
        );
    }
    imports.define(
        "wisp-sessions",
        "list-sessions",
        host_fn(|_input| async move { Ok(Value::String("sessions not exercised".into())) }),
    );
    imports.define(
        "wisp-events",
        "event-recorded",
        host_fn(|_input| async move { Ok(Value::Tuple(vec![])) }),
    );
    for name in ["watch", "unwatch", "head", "tail", "verify"] {
        imports.define(
            "wisp-chain",
            name,
            host_fn(|_input| async move { Ok(Value::String("chain not exercised".into())) }),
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
        imports.define(
            "wisp-crypto",
            name,
            host_fn(|_input| async move { Ok(Value::String("crypto not exercised".into())) }),
        );
    }
    stub_the_rest(imports, wasm)
}

async fn evaluate(instance: &mut WasmtimeInstance, source: &str) -> String {
    // Theater's call_function_with_value wraps a single argument in a tuple.
    let result = call_with_value(
        instance,
        "evaluate",
        &Value::Tuple(vec![Value::String(source.into())]),
    )
    .await
    .unwrap();
    let Value::String(result) = result else {
        panic!("evaluate output: {result:?}")
    };
    result
}

#[test]
fn test_interpreter_capture_based_engine_session_and_imports() {
    tokio::runtime::Builder::new_current_thread()
        .build()
        .unwrap()
        .block_on(engine_session());
}

async fn engine_session() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    // Compiling the evaluator recurses per expression node and exceeds the default
    // 2 MiB test stack, so build it on a large stack.
    let package = std::thread::scope(|s| {
        std::thread::Builder::new()
            .stack_size(1 << 30)
            .spawn_scoped(s, || {
                granite::compile(
                    &root.join("../interpreter/evaluator.wisp"),
                    &root.join(format!(
                        "target/interpreter-engine/{}/evaluator",
                        std::process::id()
                    )),
                    granite::EmitOptions::default(),
                )
                .unwrap()
            })
            .expect("spawn big-stack compile thread")
            .join()
            .expect("big-stack compile thread panicked")
    });
    let wasm = std::fs::read(package.wasm).unwrap();
    let metadata = packr_core::metadata::metadata_with_hashes_from_module(&wasm)
        .unwrap()
        .expect("embedded metadata readable by Theater");
    assert!(!metadata.import_hashes.is_empty());
    let engine = WasmtimeEngine::new();
    let module = engine.compile(&wasm).await.unwrap();
    let calls = Arc::new(Mutex::new(Vec::new()));
    let files = Files::default();
    let mut first = engine
        .instantiate(&module, imports(&wasm, calls.clone(), files.clone()))
        .await
        .unwrap();
    assert_eq!(
        evaluate(&mut first, "(define add-two (lambda (x) (+ x 2)))").await,
        "#<closure>"
    );
    assert_eq!(evaluate(&mut first, "(add-two 40)").await, "42");
    assert_eq!(
        evaluate(&mut first, "(include \"library.wisp\") (increment 41)").await,
        "42"
    );
    assert_eq!(*calls.lock().unwrap(), ["/bundle/library.wisp"]);
    assert!(
        evaluate(&mut first, "(define marker 0) (include \"missing.wisp\")")
            .await
            .starts_with("error:")
    );
    assert!(evaluate(&mut first, "marker").await.contains("unbound"));
    assert_eq!(evaluate(&mut first, "(add-two 40)").await, "42");
    assert!(evaluate(&mut first, "(/ 1 0)").await.starts_with("error:"));
    // require loads a module from an EXPLICIT source read through the filesystem
    // capability (not the bundle), and binds only its provides.
    assert_eq!(
        evaluate(&mut first, "(require greet \"lib/greet.wisp\") greeting").await,
        "7"
    );
    assert!(
        calls
            .lock()
            .unwrap()
            .contains(&"lib/greet.wisp".to_string())
    );
    // A second require reuses the loaded instance (no second read) — load-once.
    assert_eq!(evaluate(&mut first, "(require greet) greeting").await, "7");
    assert_eq!(
        calls
            .lock()
            .unwrap()
            .iter()
            .filter(|p| p.as_str() == "lib/greet.wisp")
            .count(),
        1
    );
    // A URL source fetches over the http-client capability instead of the filesystem.
    assert_eq!(
        evaluate(
            &mut first,
            "(require netmod \"https://example.test/netmod.wisp\") answer"
        )
        .await,
        "42"
    );
    assert!(
        calls
            .lock()
            .unwrap()
            .contains(&"GET https://example.test/netmod.wisp".to_string())
    );
    let mut second = engine
        .instantiate(&module, imports(&wasm, calls.clone(), Files::default()))
        .await
        .unwrap();
    assert!(
        evaluate(&mut second, "(add-two 40)")
            .await
            .contains("unbound")
    );
    assert_eq!(evaluate(&mut first, "(increment 41)").await, "42");
    let mut fresh = engine
        .instantiate(&module, imports(&wasm, calls.clone(), files.clone()))
        .await
        .unwrap();
    edit_session(&mut first, &mut fresh, &files).await;
    reload_session(&mut first, &files, &calls).await;
    reload_declarations_session(&mut first, &files).await;
    reload_private_records(&mut first, &files).await;
    reload_registry_records(&mut first, &files).await;
    contract_reload_session(&mut first, &files).await;
    macro_files_session(&mut first, &files).await;
    // A required file that does not read names its path and the error's place.
    files.lock().unwrap().insert(
        "lib/broken.wisp".to_string(),
        "(module broken (provide x)\n  (define x (+ 1 2)\n  (define y 3))".to_string(),
    );
    assert_eq!(
        evaluate(&mut first, "(require broken \"lib/broken.wisp\")").await,
        "error: cannot load module broken: lib/broken.wisp: line 1, column 1: unclosed parenthesis: the one that opens here is never closed; define y (line 3, column 3) is inside define x (line 2, column 3), so a ')' is missing between them"
    );
    failed_require_session(&mut first, &files, &calls).await;
    read_text_session(&mut first, &files).await;
    unsigned_host_arguments_session(&mut first).await;
}

// A verb whose host argument is unsigned takes a value already cast to an unsigned type,
// not only a plain integer (the tcp stub answers with its input).
async fn unsigned_host_arguments_session(first: &mut WasmtimeInstance) {
    for n in ["100", "(u8 100)", "(u16 100)", "(u32 100)", "(u64 100)"] {
        assert_eq!(
            evaluate(first, &format!("(tcp-receive \"c\" {n})")).await,
            r#""tcp Tuple([String(\"c\"), U32(100)])""#,
            "{n}"
        );
        assert_eq!(
            evaluate(first, &format!("(tcp-set-read-timeout {n})")).await,
            "\"tcp U64(100)\"",
            "{n}"
        );
    }
}

// A reload takes the new version's contracts: a changed contract is checked on
// the importers' rebound copies, a dropped one stops being checked, and a failed
// reload keeps the old contract with the old module.
async fn contract_reload_session(first: &mut WasmtimeInstance, files: &Files) {
    let path = "lib/contracted.wisp";
    let set = |text: &str| {
        files
            .lock()
            .unwrap()
            .insert(path.to_string(), text.to_string());
    };
    set(
        "(module contracted (provide (contract-out (f (-> string string)))) (define f (lambda (x) x)))",
    );
    assert_eq!(
        evaluate(
            first,
            "(require contracted \"lib/contracted.wisp\") (f \"a\")"
        )
        .await,
        "\"a\""
    );
    assert_eq!(
        evaluate(first, "(f 5)").await,
        "error: f: main passed s32 where string was promised (argument 1)"
    );
    set("(module contracted (provide (contract-out (f (-> s32 s32)))) (define f (lambda (x) x)))");
    assert_eq!(evaluate(first, "(reload contracted)").await, "()");
    assert_eq!(evaluate(first, "(f 5)").await, "5");
    assert_eq!(
        evaluate(first, "(f \"a\")").await,
        "error: f: main passed string where s32 was promised (argument 1)"
    );
    // a failed reload (an undeclared type in the new contract) keeps the old contract
    set(
        "(module contracted (provide (contract-out (f (-> nosuch s32)))) (define f (lambda (x) x)))",
    );
    assert!(
        evaluate(first, "(reload contracted)")
            .await
            .contains("unknown type nosuch")
    );
    assert_eq!(evaluate(first, "(f 5)").await, "5");
    assert!(
        evaluate(first, "(f \"a\")")
            .await
            .contains("where s32 was promised")
    );
    // a provide without a contract is not checked
    set("(module contracted (provide f) (define f (lambda (x) x)))");
    assert_eq!(evaluate(first, "(reload contracted)").await, "()");
    assert_eq!(evaluate(first, "(f \"a\")").await, "\"a\"");
}

// A require that fails leaves nothing behind: the next require of the same name
// reads the file again, and the error names the form that failed.
async fn failed_require_session(
    first: &mut WasmtimeInstance,
    files: &Files,
    calls: &Arc<Mutex<Vec<String>>>,
) {
    let set = |path: &str, text: &str| {
        files
            .lock()
            .unwrap()
            .insert(path.to_string(), text.to_string());
    };
    let reads = |path: &str| calls.lock().unwrap().iter().filter(|p| *p == path).count();
    // The record, global, trait and instance come before the failing form, so a
    // retry must be able to declare them again.
    let good_body = "(provide web-connection make-page)
  (record page (title string))
  (global $hits s32 mut 0)
  (trait (Shown T) (fn shown ((x T)) : string))
  (instance (Shown s32) (fn shown ((x s32)) string \"s32\"))
  (define make-page (lambda (t) (page t)))";
    set(
        "lib/web.wisp",
        &format!(
            "(module web {good_body}\n  (define broken (nope 1))\n  (define web-connection 1))"
        ),
    );
    let failed =
        "error: cannot load module web: lib/web.wisp: in (define broken ...): unbound symbol: nope";
    assert_eq!(
        evaluate(first, "(require web \"lib/web.wisp\")").await,
        failed
    );
    // Not "provides undefined name": the file is read again and fails the same way.
    assert_eq!(
        evaluate(first, "(require web \"lib/web.wisp\")").await,
        failed
    );
    assert_eq!(reads("lib/web.wisp"), 2);
    assert_eq!(
        evaluate(first, "(require web)").await,
        "error: module is not loaded; give its source like (require name \"path\"): web"
    );
    assert!(evaluate(first, "make-page").await.contains("unbound"));
    // Fixed, the same require loads it.
    set(
        "lib/web.wisp",
        &format!("(module web {good_body}\n  (define web-connection 1))"),
    );
    assert_eq!(
        evaluate(first, "(require web \"lib/web.wisp\") web-connection").await,
        "1"
    );
    assert_eq!(
        evaluate(first, "(make-page \"home\")").await,
        "(page \"home\")"
    );
    // A provided name the module never defines is a failed load too.
    set("lib/half.wisp", "(module half (provide a b) (define a 1))");
    assert_eq!(
        evaluate(first, "(require half \"lib/half.wisp\")").await,
        "error: cannot load module half: module half provides undefined name b"
    );
    set(
        "lib/half.wisp",
        "(module half (provide a b) (define a 1) (define b 2))",
    );
    assert_eq!(
        evaluate(first, "(require half \"lib/half.wisp\") (+ a b)").await,
        "3"
    );
    // A dependency's failure is named inside its requirer's, and neither stays.
    set(
        "lib/dep.wisp",
        "(module dep (provide d) (define d (car 5)))",
    );
    set(
        "lib/top.wisp",
        "(module top (require dep \"lib/dep.wisp\") (provide t) (define t d))",
    );
    assert_eq!(
        evaluate(first, "(require top \"lib/top.wisp\")").await,
        "error: cannot load module top: lib/top.wisp: in (require dep \"lib/dep.wisp\"): \
         cannot load module dep: lib/dep.wisp: in (define d ...): car/cdr expects a list"
    );
    set("lib/dep.wisp", "(module dep (provide d) (define d 5))");
    assert_eq!(
        evaluate(first, "(require top \"lib/top.wisp\") t").await,
        "5"
    );
}

// fs-read gives bytes; fs-read-text gives the same result with a string.
async fn read_text_session(first: &mut WasmtimeInstance, files: &Files) {
    files
        .lock()
        .unwrap()
        .insert("notes.txt".to_string(), "hi\nthere".to_string());
    assert_eq!(
        evaluate(first, "(fs-read-text \"notes.txt\")").await,
        "(ok \"hi\\nthere\")"
    );
    assert_eq!(
        evaluate(
            first,
            "(match (fs-read-text \"notes.txt\") ((ok s) (string-len s)) ((err e) e))"
        )
        .await,
        "8"
    );
    assert_eq!(
        evaluate(first, "(fs-read-text \"missing.txt\")").await,
        "(err \"no such file\")"
    );
    // The same match takes a host result and one a library built.
    evaluate(
        first,
        "(define read-or-fail (lambda (path) (match (fs-read-text path) ((ok s) (ok (string-len s))) ((err e) (err e)))))",
    )
    .await;
    assert_eq!(
        evaluate(first, "(read-or-fail \"notes.txt\")").await,
        "(ok 8)"
    );
    assert_eq!(
        evaluate(first, "(read-or-fail \"missing.txt\")").await,
        "(err \"no such file\")"
    );
}

// (reload NAME) re-reads a loaded module from its original source and refreshes
// every importer in the session; a failed reload changes nothing.
async fn reload_session(
    first: &mut WasmtimeInstance,
    files: &Files,
    calls: &Arc<Mutex<Vec<String>>>,
) {
    let path = "lib/counter.wisp";
    let set = |text: &str| {
        files
            .lock()
            .unwrap()
            .insert(path.to_string(), text.to_string());
    };
    let reads = || calls.lock().unwrap().iter().filter(|p| *p == path).count();
    set(
        "(module counter (provide value bump) (define value 1) (define bump (lambda (x) (+ x value))))",
    );
    assert_eq!(
        evaluate(first, "(require counter \"lib/counter.wisp\") (bump 1)").await,
        "2"
    );
    // A second importer, besides main: user holds its own copy of bump.
    assert_eq!(
        evaluate(
            first,
            "(module user (require counter) (provide via) (define via (lambda () (bump 2)))) (require user) (via)"
        )
        .await,
        "3"
    );
    // A hand copy is not an import, so reload leaves it on the old code (its body
    // still resolves top-level names in counter's current env).
    evaluate(first, "(define copied bump)").await;
    // require stays load-once: the edit is not seen until reload.
    set(
        "(module counter (provide value bump) (define value 10) (define bump (lambda (x) (* x value))))",
    );
    assert_eq!(evaluate(first, "(require counter) value").await, "1");
    assert_eq!(reads(), 1);
    // reload re-reads the remembered path and rebinds main's AND user's copies.
    assert_eq!(evaluate(first, "(reload counter)").await, "()");
    assert_eq!(reads(), 2);
    assert_eq!(evaluate(first, "value").await, "10");
    assert_eq!(evaluate(first, "(bump 1)").await, "10");
    assert_eq!(evaluate(first, "(via)").await, "20");
    assert_eq!(evaluate(first, "(copied 1)").await, "11");
    // A name the new version no longer provides is unbound everywhere and reported.
    set("(module counter (provide value) (define value 20))");
    assert_eq!(evaluate(first, "(reload counter)").await, "(bump)");
    assert_eq!(evaluate(first, "value").await, "20");
    assert!(
        evaluate(first, "bump")
            .await
            .contains("unbound symbol: bump")
    );
    assert!(
        evaluate(first, "(via)")
            .await
            .contains("unbound symbol: bump")
    );
    prefixed_reload(first, files).await;
    // Failed reloads leave the old module and every binding untouched.
    for (text, error) in [
        (
            "(module counter (provide value) (define value (car 5)))",
            "error:",
        ),
        ("42", "error: source did not define module counter"),
        (
            "(module counter (provide value missing) (define value 30))",
            "error: module counter provides undefined name missing",
        ),
    ] {
        set(text);
        let result = evaluate(first, "(reload counter)").await;
        assert!(
            result.starts_with("error:") && result.contains(error),
            "{text}: {result}"
        );
        assert_eq!(evaluate(first, "value").await, "20", "{text}");
    }
    files.lock().unwrap().remove(path);
    assert_eq!(
        evaluate(first, "(reload counter)").await,
        "error: cannot read source: lib/counter.wisp"
    );
    assert_eq!(evaluate(first, "value").await, "20");
    // The old module is still registered and reloadable once the source is fixed.
    set("(module counter (provide value) (define value 40))");
    assert_eq!(evaluate(first, "(reload counter)").await, "()");
    assert_eq!(evaluate(first, "value").await, "40");
}

/// reload finds an import under the name it was required as: a prefixed copy follows the new
/// version beside the plain one, and is dropped by its own name.
async fn prefixed_reload(first: &mut WasmtimeInstance, files: &Files) {
    let set = |text: &str| {
        files
            .lock()
            .unwrap()
            .insert("lib/pre.wisp".to_string(), text.to_string());
    };
    set("(module pre (provide level gone) (define level 1) (define gone 2))");
    assert_eq!(
        evaluate(
            first,
            "(require (prefix-in p/ pre) \"lib/pre.wisp\") (require (only-in pre level)) (list p/level p/gone level)"
        )
        .await,
        "(1 2 1)"
    );
    set("(module pre (provide level) (define level 10))");
    assert_eq!(evaluate(first, "(reload pre)").await, "(p/gone)");
    assert_eq!(evaluate(first, "(list p/level level)").await, "(10 10)");
    assert!(
        evaluate(first, "p/gone")
            .await
            .contains("unbound symbol: p/gone")
    );
}

/// A required file declares and exports macros as a typed module does, a failed load leaves
/// none behind, and reload gives importers the new macro for what they expand from then on.
async fn macro_files_session(first: &mut WasmtimeInstance, files: &Files) {
    let set = |path: &str, text: &str| {
        files
            .lock()
            .unwrap()
            .insert(path.to_string(), text.to_string());
    };
    let version = |template: &str, more: &str| {
        format!(
            "(module mac (provide grade{more})\n  (define base (lambda (x) (+ x 1)))\n  (define-syntax grade (syntax-rules () ((_ x) {template})))\n  (define-syntax spare (syntax-rules () ((_) 5))))"
        )
    };
    set("lib/mac.wisp", &version("(base x)", " spare"));
    set(
        "lib/mac-user.wisp",
        "(module mac-user (provide used) (require (prefix-in m/ mac) \"./mac.wisp\") (define used (lambda (x) (m/grade x))))",
    );
    assert_eq!(
        evaluate(
            first,
            "(require mac-user \"lib/mac-user.wisp\") (require mac) (list (used 1) (grade 1) (spare))"
        )
        .await,
        "(2 2 5)"
    );
    // The new macro is what main expands with; mac-user's code was expanded with the old.
    set("lib/mac.wisp", &version("(* 10 (base x))", ""));
    assert_eq!(evaluate(first, "(reload mac)").await, "(m/spare spare)");
    assert_eq!(evaluate(first, "(list (used 1) (grade 1))").await, "(2 20)");
    assert_eq!(
        evaluate(first, "(spare)").await,
        "error: unbound symbol: spare"
    );
    assert_eq!(evaluate(first, "(reload mac-user)").await, "()");
    assert_eq!(evaluate(first, "(used 1)").await, "20");
    // A reload that fails keeps the old macro.
    set("lib/mac.wisp", &version("(nope", ""));
    assert!(evaluate(first, "(reload mac)").await.starts_with("error:"));
    assert_eq!(evaluate(first, "(grade 1)").await, "20");
    // A macro may become a function, and a function a macro.
    set(
        "lib/mac.wisp",
        "(module mac (provide grade) (define grade (lambda (x) 30)))",
    );
    assert_eq!(evaluate(first, "(reload mac)").await, "()");
    assert_eq!(evaluate(first, "(car (list (grade 1) grade))").await, "30");
    set("lib/mac.wisp", &version("40", ""));
    assert_eq!(evaluate(first, "(reload mac)").await, "()");
    assert_eq!(evaluate(first, "(grade 1)").await, "40");
    // A form that can't expand fails the load, naming the form, and nothing is kept: not
    // the module, nor a macro the file declared outside it.
    set(
        "lib/mac-bad.wisp",
        "(define-syntax loose (syntax-rules () ((_) 1)))\n(module mac-bad (provide v) (define-syntax one (syntax-rules () ((_) 1)))\n  (define v (one 2)))",
    );
    assert_eq!(
        evaluate(first, "(require mac-bad \"lib/mac-bad.wisp\")").await,
        "error: cannot load module mac-bad: lib/mac-bad.wisp: in (define v ...): no matching syntax rule: one"
    );
    assert_eq!(
        evaluate(first, "(loose)").await,
        "error: unbound symbol: loose"
    );
    // The step limit is for what one form's macros make, not for a file's length.
    let mut long = String::from("(module long (provide last)\n");
    for i in 0..1200 {
        long.push_str(&format!(" (define a{i} (lambda (x) (+ x (* 2 {i}))))\n"));
    }
    long.push_str(" (define last (a1199 1)))");
    assert!(long.len() < 65536);
    set("lib/long.wisp", &long);
    assert_eq!(
        evaluate(first, "(require long \"lib/long.wisp\") last").await,
        "2399"
    );
}

/// Compile the retention probe (the evaluator plus `heap-mark`, its live bytes,
/// and `fire-message`, a trigger firing) with reference counting.
fn compile_rc_probe(debug_heap: bool) -> Vec<u8> {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let package = std::thread::scope(|s| {
        std::thread::Builder::new()
            .stack_size(1 << 30)
            .spawn_scoped(s, || {
                granite::compile(
                    &root.join("tests/fixtures/retention/probe.wisp"),
                    &root.join(format!(
                        "target/interpreter-engine/{}/rc-probe-{debug_heap}",
                        std::process::id()
                    )),
                    granite::EmitOptions {
                        rc: true,
                        debug_heap,
                        ..Default::default()
                    },
                )
                .unwrap()
            })
            .expect("spawn big-stack compile thread")
            .join()
            .expect("big-stack compile thread panicked")
    });
    std::fs::read(package.wasm).unwrap()
}

// (reload NAME) of a module that declares a record, variant, global, trait and
// instance (docs/proposals/RELOAD-DECLARATIONS.md): its own declarations are
// declared again, an unchanged type keeps its identity, a mut global keeps its
// value, and a failed reload restores every table.
async fn reload_declarations_session(first: &mut WasmtimeInstance, files: &Files) {
    let path = "lib/shapes.wisp";
    let set = |body: &str| {
        files.lock().unwrap().insert(
            path.to_string(),
            format!("(module shapes (provide make x-of bump hits limit size)\n{body})"),
        );
    };
    let rest = "  (define x-of (lambda (p) (pt.x p)))
  (define bump (lambda () (global.set $shape-hits (i32.add (global.get $shape-hits) 1))))
  (define hits (lambda () (global.get $shape-hits)))
  (define limit (lambda () (global.get $limit)))";
    let trait_decl = "  (trait (Sized T) (fn size ((x T)) : s32))
  (instance (Sized s32) (fn size ((x s32)) s32 x))";
    let v1 = format!(
        "  (record pt (x s32) (y s32))
  (variant shape (circle s32) (square s32))
  (global $shape-hits s32 mut 0)
  (global $limit s32 const 5)
{trait_decl}
  (define make (lambda (n) (pt n n)))
{rest}"
    );
    set(&v1);
    assert_eq!(
        evaluate(first, "(require shapes \"lib/shapes.wisp\")").await,
        "()"
    );
    evaluate(first, "(define p (make 2))").await;
    evaluate(first, "(bump)").await;
    assert_eq!(evaluate(first, "(bump)").await, "2");
    assert_eq!(evaluate(first, "(size 7)").await, "7");

    // Only a function changed: the record keeps its id, so p is still a pt; the
    // mut global keeps its value; the const takes its new initializer.
    set(&v1
        .replace("(pt n n)", "(pt (i32.add n 1) n)")
        .replace("const 5", "const 9"));
    assert_eq!(evaluate(first, "(reload shapes)").await, "()");
    assert_eq!(evaluate(first, "(hits)").await, "2");
    assert_eq!(evaluate(first, "(x-of p)").await, "2");
    assert_eq!(evaluate(first, "(x-of (make 2))").await, "3");
    assert_eq!(evaluate(first, "(limit)").await, "9");
    assert_eq!(evaluate(first, "(size 7)").await, "7");

    // The record changed: a new type. p still matches its old shape, but fails
    // the new type's accessor.
    let v3 = v1
        .replace(
            "(record pt (x s32) (y s32))",
            "(record pt (x s32) (y s32) (z s32))",
        )
        .replace("(pt n n)", "(pt n n n)");
    set(&v3);
    assert_eq!(evaluate(first, "(reload shapes)").await, "()");
    assert_eq!(evaluate(first, "(x-of (make 1))").await, "1");
    assert_eq!(
        evaluate(first, "(x-of p)").await,
        "error: expected record pt (in x-of, module shapes)"
    );
    assert_eq!(evaluate(first, "(match p ((pt a b) (+ a b)))").await, "4");
    assert_eq!(evaluate(first, "(hits)").await, "2");

    // Reloading a private record leaves another module's namesake alone.
    assert_eq!(
        evaluate(first, "(module mine (provide read-mine) (record thing (n s32)) (define saved (thing 9)) (define (read-mine) (thing.n saved))) (require mine)").await,
        "()"
    );
    set(&format!("{v3}\n  (record thing (other s32))"));
    assert_eq!(evaluate(first, "(reload shapes)").await, "()");
    assert_eq!(evaluate(first, "(read-mine)").await, "9");
    set(&v3);
    assert_eq!(evaluate(first, "(reload shapes)").await, "()");
    assert_eq!(evaluate(first, "(read-mine)").await, "9");

    // Failed reloads restore duplicate declarations and changed traits.
    evaluate(
        first,
        "(module inst (instance (Sized string) (fn size ((x string)) s32 1)))",
    )
    .await;
    for (text, error) in [
        (
            format!("{v3}\n  (record pt (x s32))"),
            "invalid or already defined type name",
        ),
        (
            format!("{v3}\n  (record thing (n s32))\n  (record thing (m s32))"),
            "invalid or already defined type name",
        ),
        (
            v3.replace("(fn size ((x T)) : s32)", "(fn size ((x T)) : s64)")
                .replace(
                    "(fn size ((x s32)) s32 x)",
                    "(fn size ((x s32)) s64 (i64.extend_i32_s x))",
                ),
            "trait Sized changed, but module inst has an instance of it",
        ),
        (
            v3.replace(trait_decl, "  (define size (lambda (x) x))"),
            "trait Sized was removed, but module inst has an instance of it",
        ),
    ] {
        set(&text);
        let result = evaluate(first, "(reload shapes)").await;
        assert!(
            result.starts_with("error:") && result.contains(error),
            "{text}: {result}"
        );
        assert_eq!(evaluate(first, "(hits)").await, "2", "{text}");
        assert_eq!(evaluate(first, "(x-of (make 1))").await, "1", "{text}");
        assert_eq!(evaluate(first, "(size 7)").await, "7", "{text}");
    }

    // Declarations the new source leaves out are retired: their names are free.
    set(&v3
        .replace("  (variant shape (circle s32) (square s32))\n", "")
        .replace("  (global $limit s32 const 5)\n", "")
        .replace(
            "(define limit (lambda () (global.get $limit)))",
            "(define limit 0)",
        ));
    assert_eq!(evaluate(first, "(reload shapes)").await, "()");
    assert_eq!(evaluate(first, "(variant shape (blob s32))").await, "()");
    assert_eq!(evaluate(first, "(global $limit s32 const 1)").await, "()");
    assert_eq!(evaluate(first, "(hits)").await, "2");
}

async fn live_bytes(instance: &mut WasmtimeInstance) -> i64 {
    match call_with_value(instance, "heap-mark", &Value::Tuple(vec![]))
        .await
        .unwrap()
    {
        Value::S32(n) => n as i64,
        other => panic!("heap-mark: {other:?}"),
    }
}

/// Run `step` `warm` times, then `n` more, and return the live-byte change over
/// the `n` (the warm-up covers first-use tables and grown buffers).
async fn growth<F>(instance: &mut WasmtimeInstance, warm: usize, n: usize, mut step: F) -> i64
where
    F: AsyncFnMut(&mut WasmtimeInstance),
{
    for _ in 0..warm {
        step(instance).await;
    }
    let before = live_bytes(instance).await;
    for _ in 0..n {
        step(instance).await;
    }
    live_bytes(instance).await - before
}

/// MEMORY.md §7 stage 4: with reference counting a session's live heap is flat
/// under a Wisp loop, repeated `define`, repeated `require` and `reload`, and
/// trigger firings. In the debug build the verifier also checks every count after
/// every export call (exact counts, no extra live objects).
#[test]
fn test_rc_session_memory_is_flat() {
    tokio::runtime::Builder::new_current_thread()
        .build()
        .unwrap()
        .block_on(rc_session_memory());
}

async fn rc_session_memory() {
    // GRANITE_RC=0 turns counting off for every compile: nothing would be freed.
    if std::env::var_os("GRANITE_RC").is_some_and(|v| v == "0") {
        return;
    }
    for debug_heap in [true, false] {
        let wasm = compile_rc_probe(debug_heap);
        let engine = WasmtimeEngine::new();
        let module = engine.compile(&wasm).await.unwrap();
        let calls = Arc::new(Mutex::new(Vec::new()));
        let files = Files::default();
        let mut s = engine
            .instantiate(&module, imports(&wasm, calls, files))
            .await
            .unwrap();
        // The debug build verifies the whole heap after each call: fewer rounds.
        let n = if debug_heap { 50 } else { 1000 };
        // The event buffer grows to twice its limit (256) and is then trimmed back:
        // a 257-firing cycle. Whole cycles start and end at the same size.
        let firings = if debug_heap { 257 } else { 39 * 257 };

        assert_eq!(
            evaluate(
                &mut s,
                "(define count (lambda (n) (if (= n 0) 0 (count (- n 1)))))"
            )
            .await,
            "#<closure>"
        );
        let loops = growth(&mut s, 10, n, async |s| {
            assert_eq!(evaluate(s, "(count 100)").await, "0");
        })
        .await;
        assert_eq!(loops, 0, "a Wisp loop: {loops} bytes over {n} evaluations");

        let defines = growth(&mut s, 10, n, async |s| {
            assert_eq!(evaluate(s, "(define x (list 1 2 3))").await, "(1 2 3)");
        })
        .await;
        assert_eq!(defines, 0, "repeated define: {defines} bytes over {n}");

        let requires = growth(&mut s, 10, n, async |s| {
            assert_eq!(
                evaluate(s, "(require greet \"lib/greet.wisp\") greeting").await,
                "7"
            );
        })
        .await;
        assert_eq!(requires, 0, "repeated require: {requires} bytes over {n}");

        let reloads = growth(&mut s, 10, n, async |s| {
            assert_eq!(evaluate(s, "(reload greet) greeting").await, "7");
        })
        .await;
        assert_eq!(reloads, 0, "repeated reload: {reloads} bytes over {n}");

        assert_eq!(
            evaluate(
                &mut s,
                "(define on-message (lambda (e) (bytes->string (car e))))"
            )
            .await,
            "#<closure>"
        );
        let fired = growth(&mut s, 600, firings, async |s| {
            call_with_value(
                s,
                "fire-message",
                &Value::Tuple(vec![Value::String("ping".into())]),
            )
            .await
            .unwrap();
        })
        .await;
        assert_eq!(fired, 0, "{firings} trigger firings: {fired} bytes");
    }
}

/// Compiled Wisp M2 (lux): the compiled and the interpreted event-parse must agree on
/// every input, not only field's corpus, since a difference would make two nodes disagree
/// about which events are valid. Seeded mutations of every corpus case (lines swapped,
/// duplicated or dropped; CR inserted; hex broken; length digits changed; scope segments
/// edited; truncation) go through both, and their printed results must be identical.
#[test]
fn compiled_eventmodel_agrees_with_the_interpreter_on_mutated_events() {
    std::thread::Builder::new()
        .stack_size(1 << 30)
        .spawn(|| {
            tokio::runtime::Builder::new_current_thread()
                .build()
                .unwrap()
                .block_on(differential_session())
        })
        .unwrap()
        .join()
        .unwrap();
}

/// A small seeded generator (xorshift64*), so a failure names a seed that replays it.
struct Rng(u64);
impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 >> 12;
        self.0 ^= self.0 << 25;
        self.0 ^= self.0 >> 27;
        self.0.wrapping_mul(0x2545F4914F6CDD1D)
    }
    fn below(&mut self, n: usize) -> usize {
        (self.next() % n.max(1) as u64) as usize
    }
}

fn mutate(text: &str, rng: &mut Rng) -> String {
    let mut lines: Vec<String> = text.split('\n').map(String::from).collect();
    for _ in 0..1 + rng.below(3) {
        let n = lines.len();
        match rng.below(9) {
            0 if n > 1 => lines.swap(rng.below(n), rng.below(n)),
            1 => {
                let i = rng.below(n);
                lines.insert(i, lines[i].clone())
            }
            2 if n > 1 => {
                lines.remove(rng.below(n));
            }
            3 => {
                let i = rng.below(n);
                lines[i].push('\r')
            }
            4 => {
                // break a hex digit, or change a digit
                let i = rng.below(n);
                let l: Vec<char> = lines[i].chars().collect();
                if !l.is_empty() {
                    let at = rng.below(l.len());
                    let repl = ['A', 'g', '0', '9', 'f', ' ', '/', '.'][rng.below(8)];
                    let mut l2 = l.clone();
                    l2[at] = repl;
                    lines[i] = l2.into_iter().collect();
                }
            }
            5 => {
                let i = rng.below(n);
                let seg = ["/x", "/", "//", "/..", "/.", "/A", "/a-b_c.d"][rng.below(7)];
                lines[i].push_str(seg)
            }
            6 => {
                let i = rng.below(n);
                let cut = rng.below(lines[i].len() + 1);
                lines[i].truncate(cut)
            }
            7 => {
                let i = rng.below(n);
                lines[i] = format!("{}{}", lines[i], rng.below(100))
            }
            _ => {
                let i = rng.below(n);
                lines.insert(
                    i,
                    ["body 0", "parent ", "link x", "kind a", "time 1"][rng.below(5)].into(),
                )
            }
        }
    }
    lines.join("\n")
}

async fn differential_session() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let dir = root.join("tests/fixtures/wisp-m2/field-104");
    // the interpreter, with the module and its requires served by the filesystem mock
    let interp = std::thread::scope(|s| {
        std::thread::Builder::new()
            .stack_size(1 << 30)
            .spawn_scoped(s, || {
                granite::compile(
                    &root.join("../interpreter/evaluator.wisp"),
                    &root.join(format!(
                        "target/differential/{}/evaluator",
                        std::process::id()
                    )),
                    granite::EmitOptions::default(),
                )
                .unwrap()
            })
            .unwrap()
            .join()
            .unwrap()
    });
    let wasm = std::fs::read(interp.wasm).unwrap();
    let engine = WasmtimeEngine::new();
    let module = engine.compile(&wasm).await.unwrap();
    let files = Files::default();
    for (path, file) in [
        ("em/summary.wisp", dir.join("summary.wisp")),
        ("em/eventmodel.wisp", dir.join("eventmodel.wisp")),
        ("std/list.wisp", root.join("../std/list.wisp")),
        ("std/str.wisp", root.join("../std/str.wisp")),
    ] {
        files
            .lock()
            .unwrap()
            .insert(path.to_string(), std::fs::read_to_string(file).unwrap());
    }
    let mut session = engine
        .instantiate(
            &module,
            imports(&wasm, Arc::new(Mutex::new(vec![])), files.clone()),
        )
        .await
        .unwrap();
    let loaded = evaluate(
        &mut session,
        "(step-limit 20000000) (require summary \"em/summary.wisp\") 1",
    )
    .await;
    assert_eq!(loaded, "1", "loading the interpreted modules");

    // the same module compiled, printing its result with the interpreter's printer
    let source = wisp_compiler::emit_wisp_module(
        &dir.join("summary.wisp"),
        &[root.join("..")],
        &root.join("../interpreter/runtime.wisp"),
    )
    .unwrap();
    let exports = r#"
(export (fn t-show ((t string)) string
  (begin (wisp-start) (global.set $wisp-steps 20000000) (utf8-safe (show (w--summary--summary (text t)))))))
"#;
    let out = root.join(format!(
        "target/differential/{}/compiled",
        std::process::id()
    ));
    let program = out.with_extension("wisp");
    std::fs::create_dir_all(out.parent().unwrap()).unwrap();
    std::fs::write(&program, format!("{source}\n{exports}")).unwrap();
    let compiled = std::thread::scope(|s| {
        std::thread::Builder::new()
            .stack_size(1 << 30)
            .spawn_scoped(s, || {
                granite::compile(&program, &out, granite::EmitOptions::default()).unwrap()
            })
            .unwrap()
            .join()
            .unwrap()
    });
    let cwasm = std::fs::read(compiled.wasm).unwrap();
    let cmodule = engine.compile(&cwasm).await.unwrap();
    let mut pkg = engine
        .instantiate(&cmodule, stub_the_rest(HostImports::new(), &cwasm))
        .await
        .unwrap();

    let corpus = dir.join("corpus");
    let cases: Vec<String> = std::fs::read_to_string(corpus.join("cases"))
        .unwrap()
        .lines()
        .map(|n| std::fs::read_to_string(corpus.join(format!("{n}.txt"))).unwrap())
        .collect();
    let seed = std::env::var("WISP_DIFF_SEED")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(0x5eed_0305u64);
    let rounds: usize = std::env::var("WISP_DIFF_ROUNDS")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(6);
    let mut rng = Rng(seed);
    let mut checked = 0;
    for round in 0..rounds {
        for (i, case) in cases.iter().enumerate() {
            let text = if round == 0 {
                case.clone()
            } else {
                mutate(case, &mut rng)
            };
            // the text goes in through the filesystem mock, as a file a node reads would
            files
                .lock()
                .unwrap()
                .insert("em/in.txt".to_string(), text.clone());
            let interpreted = evaluate(
                &mut session,
                "(summary (match (fs-read-text \"em/in.txt\") ((ok t) t) ((err e) e)))",
            )
            .await;
            let Value::String(compiled) = call_with_value(
                &mut pkg,
                "t-show",
                &Value::Tuple(vec![Value::String(text.clone())]),
            )
            .await
            .unwrap() else {
                panic!("t-show output")
            };
            assert_eq!(
                compiled,
                interpreted,
                "seed {seed:#x} round {round} case {i}: the two parsers disagree on a {}-byte text starting {:?}",
                text.len(),
                text.chars().take(200).collect::<String>()
            );
            checked += 1;
        }
    }
    println!("differential: {checked} texts, compiled == interpreted");
}

async fn edit_session(first: &mut WasmtimeInstance, fresh: &mut WasmtimeInstance, files: &Files) {
    let path = "points.wisp";
    let original = r#"; é (define bonus 123)
(module points
  (provide score entries cache)
  (define note "not a ) (define bonus 42)")
  (define cache (hash-map))
  (define (entries) (map-count cache))
  (define bonus 2) ; keep me
  (define (score n) (* bonus n)))
"#;
    let set = |src: &str| {
        files.lock().unwrap().insert(path.into(), src.into());
    };
    set(original);
    for (form, want) in [
        (
            r#"(require points "points.wisp") (map-set! cache "a" 1) (score 3)"#,
            "6",
        ),
        ("(in-module points (source bonus))", r#""(define bonus 2)""#),
        (
            "(in-module points (define cache (hash-map))) (entries)",
            "1",
        ),
        ("(in-module points (changes))", "()"),
        ("(in-module points (define bonus 55)) (score 3)", "165"),
        ("(in-module points (define bonus 5))", "()"),
        (
            "(in-module points (diff))",
            r#"((bonus "(define bonus 2)" "(define bonus 5)"))"#,
        ),
        ("(in-module points (define (score n) (+ n bonus)))", "()"),
        ("(in-module points (changes))", "(bonus score)"),
        ("(in-module points (discard bonus)) (score 3)", "5"),
        ("(in-module points (discard)) (score 3)", "6"),
        ("(in-module points (changes))", "()"),
        ("(in-module points (define (score n) (+ bonus n)))", "()"),
        ("(in-module points (define bonus 500)) (score 3)", "503"),
        ("(entries)", "1"),
    ] {
        assert_eq!(evaluate(first, form).await, want, "{form}");
    }
    assert!(
        evaluate(first, "(module points (define bonus 0))")
            .await
            .contains("discard")
    );
    assert!(
        evaluate(first, "(in-module points (define bonus missing))")
            .await
            .starts_with("error:")
    );
    assert_eq!(evaluate(first, "(score 3)").await, "503");
    set("; external edit");
    assert!(
        evaluate(first, "(in-module points (save))")
            .await
            .contains("file changed")
    );
    assert_eq!(files.lock().unwrap()[path], "; external edit");
    assert!(evaluate(first, "(reload points)").await.contains("discard"));
    assert_eq!(
        evaluate(first, "(in-module points (changes))").await,
        "(bonus score)"
    );
    set(original);
    let saved = original
        .replace("bonus 2)", "bonus 500)")
        .replace("(* bonus n)", "(+ bonus n)");
    assert_eq!(evaluate(first, "(in-module points (save))").await, "()");
    assert_eq!(files.lock().unwrap()[path], saved);
    assert_eq!(evaluate(first, "(in-module points (changes))").await, "()");
    assert_eq!(evaluate(first, "(entries)").await, "1");
    assert_eq!(
        evaluate(
            first,
            "(in-module points (define bonus 7)) (in-module points (discard)) (score 3)"
        )
        .await,
        "503"
    );
    assert_eq!(
        evaluate(
            fresh,
            r#"(require points "points.wisp") (list (score 3) (entries))"#
        )
        .await,
        "(503 0)"
    );
    set(&saved.replace("bonus 500", "bonus 4"));
    assert_eq!(evaluate(first, "(reload points) (score 3)").await, "7");
    assert_eq!(
        evaluate(first, "(in-module points (source bonus))").await,
        r#""(define bonus 4)""#
    );
    files
        .lock()
        .unwrap()
        .insert("denied.wisp".into(), "(module denied (define x 1))".into());
    assert_eq!(
        evaluate(
            first,
            r#"(require denied "denied.wisp") (in-module denied (define x 2))"#
        )
        .await,
        "()"
    );
    assert!(
        evaluate(first, "(in-module denied (save))")
            .await
            .contains("could not save")
    );
    assert_eq!(evaluate(first, "(in-module denied (changes))").await, "(x)");
}

async fn reload_private_records(first: &mut WasmtimeInstance, files: &Files) {
    let path = "lib/private-client.wisp";
    let template = r#"(module cells (provide def)
        (define-syntax def (syntax-rules ()
          ((_ make get extra) (begin (record pt (x s32) (y s32))
            (define (make v) (pt v 0)) (define (get p) (pt.x p))))
          ((_ make get) (begin (record pt (x s32))
            (define (make v) (pt v)) (define (get p) (pt.x p)))))))"#;
    assert_eq!(evaluate(first, template).await, "()");
    let set = |extra: &str, delta: i32| {
        files.lock().unwrap().insert(
            path.to_string(),
            format!(
                "(module private-client (provide mk-cell get-cell adjust) (require cells)
             {extra} (def mk-cell get-cell) (define (adjust v) (+ {delta} (get-cell v))))"
            ),
        );
    };
    set("", 1);
    assert_eq!(
        evaluate(
            first,
            r#"(require private-client "lib/private-client.wisp")"#
        )
        .await,
        "()"
    );
    assert_eq!(
        evaluate(first, "(define held (mk-cell 7)) (adjust held)").await,
        "8"
    );
    set("(def make-other get-other)", 100);
    assert_eq!(evaluate(first, "(reload private-client)").await, "()");
    assert_eq!(evaluate(first, "(adjust held)").await, "107");
    assert!(
        evaluate(
            first,
            "(in-module private-client (define adjust (lambda (v) (get-other v)))) (adjust held)"
        )
        .await
        .contains("expected record pt")
    );
    assert_eq!(
        evaluate(first, "(in-module private-client (discard)) (adjust held)").await,
        "107"
    );
    set(
        "(def make-other get-other) (record twice (x s32)) (record twice (y s32))",
        50,
    );
    assert!(
        evaluate(first, "(reload private-client)")
            .await
            .starts_with("error:")
    );
    assert_eq!(evaluate(first, "(adjust held)").await, "107");
    set("", 5);
    assert_eq!(evaluate(first, "(reload private-client)").await, "()");
    assert_eq!(evaluate(first, "(adjust held)").await, "12");

    // The declaration site is unchanged, but an incompatible schema must
    // still receive a fresh nominal id.
    {
        let mut sources = files.lock().unwrap();
        let src = sources.get_mut(path).unwrap();
        *src = src.replace("(def mk-cell get-cell)", "(def mk-cell get-cell changed)");
    }
    assert_eq!(evaluate(first, "(reload private-client)").await, "()");
    assert!(
        evaluate(first, "(adjust held)")
            .await
            .contains("expected record pt")
    );
    assert_eq!(evaluate(first, "(adjust (mk-cell 7))").await, "12");
}

async fn reload_registry_records(first: &mut WasmtimeInstance, files: &Files) {
    let path = "lib/registry.wisp";
    let set = |extra: &str, delta: i32| {
        files.lock().unwrap().insert(
            path.into(),
            format!(
                r#"(module registry (provide saved use-saved)
          (define-syntax install (syntax-rules ()
            ((_ dst) (begin (record pt (x s32))
              (map-set! dst "v" (pt 7))
              (map-set! dst "get" (lambda (p) (pt.x p)))))))
          (define reg (hash-map)) (define other (hash-map))
          {extra}
          (install reg)
          (define (fetch k) (match (map-get reg k) ((some val) val) ((none) 0)))
          (define saved (fetch "v"))
          (define (use-saved p) (+ {delta} ((fetch "get") p))))"#
            ),
        );
    };
    set("", 1);
    assert_eq!(
        evaluate(
            first,
            r#"(require registry "lib/registry.wisp") (define kept saved) (use-saved kept)"#
        )
        .await,
        "8"
    );
    set("(install other)", 100);
    assert_eq!(
        evaluate(first, "(reload registry) (use-saved kept)").await,
        "107"
    );
}
