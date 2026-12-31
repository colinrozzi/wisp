//! `theater-repl check`: read Wisp files without running them. The work is done by
//! `wisp/interpreter/check.wisp`, compiled into this binary by build.rs, so files are read
//! by the reader sessions use. Needs no daemon.
use anyhow::{Context, Result};
use std::path::{Path, PathBuf};
use wisp_compiler::interpreter::Checker;

const CHECKER_WASM: &[u8] = include_bytes!(concat!(env!("OUT_DIR"), "/check.wasm"));

/// Print each file's findings as "PATH: error: ..." or "PATH: warning: ...". True if none
/// is an error.
pub fn run(paths: &[PathBuf]) -> Result<bool> {
    let mut files = vec![];
    for path in paths {
        if path.is_dir() {
            wisp_files(path, &mut files)?;
        } else {
            files.push(path.clone());
        }
    }
    let checker = Checker::from_wasm(CHECKER_WASM)?;
    let mut clean = true;
    for file in &files {
        for finding in check_file(&checker, file)? {
            clean &= !finding.starts_with("error");
            println!("{}: {finding}", file.display());
        }
    }
    Ok(clean)
}

/// A file that can't be read is a finding too, so the others are still checked.
fn check_file(checker: &Checker, file: &Path) -> Result<Vec<String>> {
    let bytes = match std::fs::read(file) {
        Ok(bytes) => bytes,
        Err(error) => return Ok(vec![format!("error: {error}")]),
    };
    match String::from_utf8(bytes) {
        Ok(source) => checker
            .check(&source)
            .with_context(|| format!("checking {}", file.display())),
        Err(_) => Ok(vec!["error: not valid UTF-8".into()]),
    }
}

/// Every *.wisp under `dir`, in name order, passing over hidden directories (.git) and
/// symlinked ones.
fn wisp_files(dir: &Path, out: &mut Vec<PathBuf>) -> Result<()> {
    let mut entries = std::fs::read_dir(dir)
        .and_then(|entries| entries.collect::<std::io::Result<Vec<_>>>())
        .with_context(|| format!("reading {}", dir.display()))?;
    entries.sort_by_key(|entry| entry.file_name());
    for entry in entries {
        let path = entry.path();
        if entry.file_type()?.is_dir() {
            if !entry.file_name().to_string_lossy().starts_with('.') {
                wisp_files(&path, out)?;
            }
        } else if path.extension().is_some_and(|e| e == "wisp") && path.is_file() {
            out.push(path);
        }
    }
    Ok(())
}
