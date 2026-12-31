//! Wisp has its own reader, so it is held to the examples Granite's tokenizer is held to
//! (`granite::shared_syntax`).
use granite::shared_syntax::{FAILS, READS};
use std::path::Path;
use wisp_compiler::interpreter::InterpreterImage;

#[test]
fn wisp_reads_them_as_granite_does() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let wasm = granite::compile(
        &root.join("../interpreter/evaluator.wisp"),
        &root.join(format!("target/shared-syntax/{}/wisp", std::process::id())),
        Default::default(),
    )
    .unwrap()
    .wasm;
    let mut session = InterpreterImage::load(wasm).unwrap().session().unwrap();
    let mut quoted = |forms: &str| session.evaluate(&format!("(quote ({forms}))")).unwrap();
    for (source, expected) in READS {
        let forms = quoted(source);
        assert!(!forms.starts_with("error"), "{source}: {forms}");
        assert_eq!(forms, quoted(expected), "{source}");
    }
    for (source, message, line, column) in FAILS {
        let error = session.evaluate(source).unwrap();
        let expected = format!("line {line}, column {column}: {message}");
        assert!(error.contains(&expected), "{source}: {error}");
    }
}
