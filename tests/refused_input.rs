//! An export that refuses its input (status -1) says why in its out slots. It used to
//! leave them as they were, so Pack read the last call's result, already freed, as the
//! error text, and freed it again (ticket t-27596c3cdfd0).

use granite::compiler::{self, EmitOptions};
use packr_core::abi::Value;
use packr_core::{HostImports, Val, WasmEngine, WasmInstance, call_with_value};
use packr_wasmtime::{WasmtimeEngine, WasmtimeInstance};
use std::path::PathBuf;

const SOURCE: &str = r#"
(export (fn greet ((name string)) string (string-append "a secret for " name)))
(export (fn inc ((x s32)) s32 (i32.add x 1)))
(export (fn both ((x s32) (name string)) string name))
"#;

const REFUSED: &str = "the input is not a valid value of the parameters' types";

fn block_on(test: impl Future<Output = ()>) {
    tokio::runtime::Builder::new_current_thread()
        .build()
        .unwrap()
        .block_on(test);
}

/// `debug_heap`: freeing a block twice traps.
async fn instance(name: &str, debug_heap: bool) -> WasmtimeInstance {
    let dir = PathBuf::from(env!("CARGO_TARGET_TMPDIR"))
        .join(format!("refused-input/{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let source = dir.join(format!("{name}.wisp"));
    std::fs::write(&source, SOURCE).unwrap();
    let emit = EmitOptions {
        debug_heap,
        ..EmitOptions::default()
    };
    let wasm = compiler::compile(&source, &dir.join(name), emit)
        .unwrap()
        .wasm;
    let engine = WasmtimeEngine::new();
    let module = engine.compile(&std::fs::read(wasm).unwrap()).await.unwrap();
    engine
        .instantiate(&module, HostImports::new())
        .await
        .unwrap()
}

/// The heap's live blocks, from `__granite_heap_stats`.
async fn live_blocks(guest: &mut WasmtimeInstance) -> u32 {
    let stats = guest.call("__granite_heap_stats", &[]).await.unwrap();
    let mut blocks = [0; 4];
    let at = stats[0].as_i32().unwrap() as usize + 4;
    guest.read_memory(at, &mut blocks).unwrap();
    u32::from_le_bytes(blocks)
}

async fn greet(guest: &mut WasmtimeInstance) {
    let answer = call_with_value(guest, "greet", &Value::String("ann".into())).await;
    assert_eq!(answer.unwrap(), Value::String("a secret for ann".into()));
}

#[test]
fn a_refusal_says_why_and_not_the_last_answer() {
    block_on(async {
        let mut guest = instance("says", false).await;
        greet(&mut guest).await;
        let before = live_blocks(&mut guest).await;
        for (export, input) in [
            ("inc", Value::String("x".into())),
            ("greet", Value::S32(1)),
            ("both", Value::S32(1)),
        ] {
            let error = call_with_value(&mut guest, export, &input)
                .await
                .unwrap_err()
                .to_string();
            assert_eq!(
                error,
                format!("guest function '{export}' returned an error: {REFUSED}")
            );
            // nothing freed that wasn't this call's, and nothing left behind
            assert_eq!(live_blocks(&mut guest).await, before, "{export}");
            greet(&mut guest).await;
        }
    });
}

/// What the host does with the slots after a refusal must not trap: Pack ignores a trap
/// in `__pack_free`, so this frees the text itself.
#[test]
fn a_refusal_can_be_freed() {
    block_on(async {
        const SLOTS: i32 = 16 * 1024;
        let mut guest = instance("freed", true).await;
        greet(&mut guest).await;
        let args = [0, 0, SLOTS, SLOTS + 4].map(Val::I32);
        let status = guest.call("inc", &args).await.unwrap();
        assert_eq!(status[0].as_i32(), Some(-1));
        let mut slots = [0; 8];
        guest.read_memory(SLOTS as usize, &mut slots).unwrap();
        let [ptr, len] = [0, 4].map(|i| i32::from_le_bytes(slots[i..i + 4].try_into().unwrap()));
        guest
            .call("__pack_free", &[Val::I32(ptr), Val::I32(len)])
            .await
            .expect("free the error text");
    });
}
