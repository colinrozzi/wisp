//! The Wisp actor as a wasm module.
use std::path::Path;
use wasmtime::{Config, Engine, ExternType, Module};

/// The Wisp actor declares a small, growable memory instead of a fixed 2 GiB.
#[test]
fn actor_memory_is_growable() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let out = root.join(format!("target/actor-module/{}/actor", std::process::id()));
    let path = granite::compile(&root.join("../actor/actor.wisp"), &out, Default::default())
        .unwrap()
        .wasm;
    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).unwrap();
    let module = Module::from_file(&engine, &path).unwrap();
    std::fs::remove_file(&path).unwrap();
    let memory = module
        .exports()
        .find_map(|e| match e.ty() {
            ExternType::Memory(m) if e.name() == "memory" => Some(m),
            _ => None,
        })
        .expect("actor exports memory");
    assert_eq!(memory.maximum(), None);
    assert!(memory.minimum() <= 64, "{} initial pages", memory.minimum());
    assert!(module.exports().any(|e| e.name() == "__granite_heap_stats"));
}
