//! Wisp uses Granite as another project would (docs/proposals/GRANITE-BOUNDARY.md): the
//! crate, by what is at its root, and no file beside `wisp/`. So wisp/ can be a repo.
use std::path::{Path, PathBuf};

/// What still reaches across, each with why in the document's list for the split.
const LEFT: &[&str] = &[
    "actor/theater-repl/tests/call_lists.rs",
    "actor/theater-repl/tests/typed_actor.rs",
];

/// Folders beside `wisp/`, and Granite's, that `wisp/` has none of: climbing two folders to
/// one is climbing out, wherever a path starts.
const GRANITES: &[&str] = &["src/", "tests/", "docs/", "wisp-repl/"];
/// Folders that both have, so it depends on where the path starts.
const BOTH: &[&str] = &["std/", "examples/"];

fn sources(dir: &Path, out: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        let name = path.file_name().unwrap().to_str().unwrap().to_string();
        if path.is_dir() {
            if name != "target" && name != "compiled" && !name.starts_with('.') {
                sources(&path, out);
            }
        } else if name.ends_with(".rs") || name.ends_with(".wisp") {
            out.push(path);
        }
    }
}

#[test]
fn wisp_uses_only_granites_api() {
    let wisp = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let mut files = Vec::new();
    sources(wisp, &mut files);
    let mut across = Vec::new();
    for file in &files {
        let inside = file.strip_prefix(wisp).unwrap();
        if inside.ends_with("compiler/tests/boundary.rs") {
            continue;
        }
        let text = std::fs::read_to_string(file).unwrap();
        // A path climbs out from the file's folder, or from its crate's, one above it.
        let depth = inside.components().count() - 1;
        let out = "../".repeat(if text.contains("CARGO_MANIFEST_DIR") {
            depth
        } else {
            depth + 1
        });
        let climbs = GRANITES
            .iter()
            .any(|name| text.contains(&format!("../../{name}")))
            || BOTH
                .iter()
                .any(|name| text.contains(&format!("{out}{name}")));
        if climbs || text.contains("granite::compiler") {
            across.push(inside.to_str().unwrap().to_string());
        }
    }
    across.sort();
    assert_eq!(across, LEFT, "see docs/proposals/GRANITE-BOUNDARY.md");
}
