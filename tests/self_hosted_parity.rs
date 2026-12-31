//! The frozen self-hosted compiler (examples/wisp-compiler.wisp) and this one give the
//! same programs the same meaning: each is compiled by both, and its exports called.
use std::path::{Path, PathBuf};
use std::sync::OnceLock;

use granite::compiler;
use pack::abi::Value;
use wasmtime::Module;

#[path = "support/cgrf_guest.rs"]
mod cgrf_guest;
use cgrf_guest::Guest;

fn compile(source: &Path, name: &str) -> PathBuf {
    let out = Path::new(env!("CARGO_MANIFEST_DIR")).join(format!(
        "target/self-hosted-parity/{}/{name}",
        std::process::id()
    ));
    compiler::compile(source, &out, Default::default())
        .unwrap()
        .wasm
}

fn self_hosted_compiler() -> &'static Module {
    static MODULE: OnceLock<Module> = OnceLock::new();
    MODULE.get_or_init(|| {
        let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/wisp-compiler.wisp");
        Module::from_file(&cgrf_guest::engine(), compile(&source, "compiler")).unwrap()
    })
}

fn compare(file: &str, cases: &[(&str, &[i32], i32)]) {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join(file);
    let engine = cgrf_guest::engine();
    let wasm = compile(&path, path.file_stem().unwrap().to_str().unwrap());
    let mut compiled = Guest::new(&Module::from_file(&engine, wasm).unwrap());
    let source = Value::String(std::fs::read_to_string(&path).unwrap());
    let Value::String(wat) = Guest::new(self_hosted_compiler()).call("compile-source", source)
    else {
        panic!("expected WAT")
    };
    let mut self_compiled = Guest::new(&Module::new(&engine, &wat).unwrap());
    for &(name, args, expected) in cases {
        let input = match args {
            [n] => Value::S32(*n),
            _ => Value::Tuple(args.iter().copied().map(Value::S32).collect()),
        };
        let actual = compiled.call(name, input);
        assert_eq!(actual, Value::S32(expected), "Rust: {file} {name}");
        // The self-hosted compiler emits a plain Wasm ABI rather than Pack wrappers.
        let Guest {
            store, instance, ..
        } = &mut self_compiled;
        let actual = match args {
            [] => instance
                .get_typed_func::<(), i32>(&mut *store, name)
                .unwrap()
                .call(store, ()),
            [n] => instance
                .get_typed_func::<i32, i32>(&mut *store, name)
                .unwrap()
                .call(store, *n),
            _ => panic!("unsupported test arity"),
        };
        assert_eq!(actual.unwrap(), expected, "self-hosted: {file} {name}");
    }
}

#[test]
fn factorial() {
    compare(
        "examples/factorial-test.wisp",
        &[("factorial", &[0], 1), ("factorial", &[6], 720)],
    );
}

#[test]
fn records() {
    compare(
        "examples/record-test.wisp",
        &[("test", &[], 30), ("test2", &[], 7)],
    );
}

#[test]
fn example_macros() {
    compare(
        "examples/macro-test.wisp",
        &[
            ("double", &[21], 42),
            ("add-five", &[37], 42),
            ("factorial", &[6], 720),
            ("test-when", &[0], 0),
            ("test-when", &[7], 49),
        ],
    );
}

#[test]
fn generics() {
    compare(
        "tests/fixtures/self_hosted/generics.wisp",
        &[
            ("twice", &[21], 42),
            ("twice", &[-3], -6),
            ("float-double", &[], 1),
            ("projection", &[], 42),
            ("boxed", &[], 42),
        ],
    );
}

#[test]
fn variant() {
    compare(
        "tests/fixtures/self_hosted/variant.wisp",
        &[("test-present", &[], 42), ("test-absent", &[], 0)],
    );
}

#[test]
fn primitives() {
    compare(
        "tests/fixtures/self_hosted/primitives.wisp",
        &[
            ("wrap", &[], i32::MIN),
            ("unsigned-div", &[], i32::MAX),
            ("signed-rem", &[], 0),
            ("shift", &[], 2),
            ("rotate", &[], 1),
            ("compare-unsigned", &[], 1),
            ("utf8-length", &[], 2),
            ("byte-at", &[], 98),
            ("append-strings", &[], 1),
            ("slice-string", &[], 1),
        ],
    );
}

#[test]
fn i64_primitives() {
    compare(
        "tests/fixtures/self_hosted/i64_primitives.wisp",
        &[
            ("shift-mask", &[], 2),
            ("rotate-left", &[], -1),
            ("rotate-right", &[], 1),
            ("signed-shift", &[], -1),
            ("unsigned-shift", &[], 1),
            ("signed-compare", &[], 1),
            ("unsigned-compare", &[], 1),
            ("bitwise", &[], 16),
        ],
    );
}

#[test]
fn floats() {
    compare(
        "tests/fixtures/self_hosted/floats.wisp",
        &[
            ("double-rounding", &[], 1),
            ("single-rounding", &[], 1),
            ("infinity", &[], 1),
            ("not-a-number", &[], 1),
            ("truncate", &[], -2),
        ],
    );
}

#[test]
fn collections() {
    compare(
        "tests/fixtures/self_hosted/collections.wisp",
        &[
            ("list-sum", &[], 42),
            ("list-push-result", &[], 42),
            ("option-present", &[], 42),
            ("option-absent", &[], 7),
            ("result-ok", &[], 42),
            ("result-err", &[], 4),
            ("tuple-argument", &[], 42),
            ("nested-list", &[], 42),
            ("record-list", &[], 42),
            ("variant-list", &[], 42),
            ("nested-option", &[], 42),
        ],
    );
}

#[test]
fn globals() {
    compare(
        "tests/fixtures/self_hosted/globals.wisp",
        &[
            ("current", &[], 0),
            ("next", &[], 2),
            ("next", &[], 4),
            ("lexical", &[], 4),
            ("reset", &[], 0),
            ("next", &[], 2),
            ("initialize-list", &[], 42),
            ("ratio", &[], 1),
        ],
    );
}

#[test]
fn macros() {
    compare(
        "tests/fixtures/self_hosted/macros.wisp",
        &[
            ("answer", &[], 42),
            ("sum", &[], 42),
            ("lazy", &[], 42),
            ("duplicate", &[], 3),
            ("calls", &[], 2),
        ],
    );
}
