//! Run with `cargo run --example interpreter` in wisp/compiler. Each line is a REPL input;
//! use `(begin ...)` to group expressions, and `:quit` or EOF to exit.

use std::io::{self, BufRead, IsTerminal, Write};
use std::path::Path;

use anyhow::{Result, bail};
use wisp_compiler::interpreter::Interpreter;

fn main() -> Result<()> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let artifacts = granite::compile(
        &root.join("../interpreter/evaluator.wisp"),
        &root.join("target/interpreter/evaluator"),
        granite::EmitOptions::default(),
    )?;
    let mut session = Interpreter::load(artifacts.wasm)?;
    // Load unchanged compiled-Wisp source before entering the same session.
    for path in std::env::args_os().skip(1) {
        let path = Path::new(&path);
        let output = session.load_file(path)?;
        if output.starts_with("error:") {
            bail!("{}: {output}", path.display());
        }
    }
    let input = io::stdin();
    let interactive = input.is_terminal();
    if interactive {
        println!("Interpreted Wisp — :quit to exit");
    }
    let mut lines = input.lock().lines();
    loop {
        if interactive {
            print!("wisp> ");
            io::stdout().flush()?;
        }
        let Some(line) = lines.next() else { break };
        let line = line?;
        if matches!(line.trim(), ":quit" | ":q") {
            break;
        }
        if line.trim().is_empty() {
            continue;
        }
        match session.evaluate(&line) {
            Ok(output) => println!("{output}"),
            Err(error) => eprintln!("error: {error:#}"),
        }
    }
    Ok(())
}
