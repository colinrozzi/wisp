//! Build a bundled package (0290): the Wisp actor with a source tree built in.
//!
//!   cargo run --example bundle -- OUT_STEM ROOT FILE...
//!
//! Each FILE is a path under ROOT, embedded under that same relative path; the
//! standard library (std/list, std/result, std/str) is added unless ROOT has its
//! own. Writes OUT_STEM.wisp (the generated source) and OUT_STEM.wasm.
use anyhow::{Context, Result, ensure};
use std::path::{Path, PathBuf};
use wisp_interpreter_actor::bundle;

fn main() -> Result<()> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    ensure!(args.len() >= 3, "usage: bundle OUT_STEM ROOT FILE...");
    let (out, root) = (PathBuf::from(&args[0]), PathBuf::from(&args[1]));
    let actor_main = Path::new(env!("CARGO_MANIFEST_DIR")).join("../actor-main.wisp");
    let mut sources = bundle::std_sources(&actor_main)?;
    for file in &args[2..] {
        let text = std::fs::read_to_string(root.join(file)).with_context(|| file.clone())?;
        sources.insert(file.clone(), text);
    }
    let wasm = bundle::build(&actor_main, &sources, &out)?;
    println!("{} ({} sources)", wasm.display(), sources.len());
    Ok(())
}
