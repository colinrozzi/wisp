// Compile the Wisp actor, which is generated and not in git, and stamp a version
// into the binary so `theater-repl version` can report it.
// Version preference: an explicit THEATER_REPL_VERSION (CI sets it to the release
// tag), then `git describe`, then the crate version.
use std::path::{Path, PathBuf};
use std::process::Command;

#[allow(dead_code)]
#[path = "src/granite_crypto.rs"]
mod granite_crypto;

fn main() {
    compile_actor();
    compile_checker();
    write_actor_sources();

    let version = std::env::var("THEATER_REPL_VERSION")
        .ok()
        .filter(|s| !s.is_empty())
        .or_else(git_describe)
        .unwrap_or_else(|| {
            format!(
                "v{}",
                std::env::var("CARGO_PKG_VERSION").unwrap_or_else(|_| "0.0.0".into())
            )
        });
    println!("cargo:rustc-env=THEATER_REPL_VERSION={version}");
    println!("cargo:rerun-if-env-changed=THEATER_REPL_VERSION");
    // Re-stamp when the checked-out commit/tag moves.
    // Ask git where they are: in a worktree `.git` is a file, and a path that doesn't
    // exist would rerun this script, and so recompile the actor, on every build.
    for name in ["HEAD", "packed-refs"] {
        if let Some(path) = git_path(name).filter(|p| Path::new(p).exists()) {
            println!("cargo:rerun-if-changed={path}");
        }
    }
}

/// Compile `../actor.wisp` to `$OUT_DIR/actor.wasm` (which main.rs embeds) and copy
/// it to `../actor.wasm` (which `--actor-dir`, the manifest and the tests read).
///
/// Granite is a build-dependency, so this runs in-process: a nested `cargo` would
/// wait forever on the shared build lock its parent holds (lib/shims/cargo).
fn compile_actor() {
    // Everything actor.wisp can include. Granite's own source needs no line:
    // changing a build-dependency reruns this script.
    for path in [
        "../actor.wisp",
        "../actor-main.wisp",
        "../../interpreter",
        "../actor.wasm",
    ] {
        println!("cargo:rerun-if-changed={path}");
    }
    println!("cargo:rerun-if-changed=../granite-crypto.wasm");
    println!("cargo:rerun-if-changed=../granite-crypto.toml");
    println!("cargo:rerun-if-env-changed=GRANITE_RC");
    println!("cargo:rerun-if-env-changed=GRANITE_DEBUG_HEAP");

    // The interpreter relies on reference counting (see wisp/actor/build.sh).
    if std::env::var_os("GRANITE_RC").is_some_and(|v| v == "0") {
        panic!("the Wisp interpreter needs reference counting; unset GRANITE_RC=0");
    }

    let manifest_dir = PathBuf::from(std::env::var_os("CARGO_MANIFEST_DIR").unwrap());
    let out_dir = PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
    let source = manifest_dir.join("../actor.wisp");
    let out_stem = out_dir.join("actor");
    // Compiling actor.wisp recurses deeply: use the 1 GiB stack `granite` itself uses.
    let compiled = std::thread::Builder::new()
        .stack_size(1 << 30)
        .spawn(move || granite::compiler::compile(&source, &out_stem, Default::default()))
        .unwrap()
        .join()
        .unwrap();
    if let Err(error) = compiled {
        panic!("compiling wisp/actor/actor.wisp failed: {error:#}");
    }
    check_granite_crypto_pin(&manifest_dir);
    let actor = std::fs::read(out_dir.join("actor.wasm")).unwrap();
    let composed = granite_crypto::compose(actor, granite_crypto::COMPONENT)
        .unwrap_or_else(|error| panic!("composing the actor with granite-crypto: {error:#}"));
    std::fs::write(out_dir.join("actor.wasm"), composed).unwrap();

    publish(
        &out_dir.join("actor.wasm"),
        &manifest_dir.join("../actor.wasm"),
    );
}

/// Compile the interpreter's `check.wisp` to `$OUT_DIR/check.wasm`, which src/check.rs embeds.
/// compile_actor already watches the interpreter's sources and GRANITE_RC.
fn compile_checker() {
    let manifest_dir = PathBuf::from(std::env::var_os("CARGO_MANIFEST_DIR").unwrap());
    let out_dir = PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
    let source = manifest_dir.join("../../interpreter/check.wisp");
    if let Err(error) =
        granite::compiler::compile(&source, &out_dir.join("check"), Default::default())
    {
        panic!("compiling wisp/interpreter/check.wisp failed: {error:#}");
    }
}

/// Refuse a granite-crypto.wasm whose sha256 isn't the one granite-crypto.toml pins.
fn check_granite_crypto_pin(manifest_dir: &Path) {
    use sha2::Digest;
    let pin: toml::Table = toml::from_str(
        &std::fs::read_to_string(manifest_dir.join("../granite-crypto.toml")).unwrap(),
    )
    .unwrap();
    let want = pin["sha256"].as_str().unwrap();
    let got: String = sha2::Sha256::digest(granite_crypto::COMPONENT)
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect();
    assert_eq!(
        got, want,
        "wisp/actor/granite-crypto.wasm is not the release granite-crypto.toml pins"
    );
}

/// The actor's own Wisp sources, `actor-main.wisp`, the interpreter and the
/// standard library, as `$OUT_DIR/actor_sources.rs` (`ACTOR_SOURCES`, paths
/// relative to wisp/). `theater-repl bundle` compiles packages against them
/// (0290), so a package built by a release carries that release's interpreter.
fn write_actor_sources() {
    println!("cargo:rerun-if-changed=../../std");
    let manifest_dir = PathBuf::from(std::env::var_os("CARGO_MANIFEST_DIR").unwrap());
    let wisp = std::fs::canonicalize(manifest_dir.join("../..")).unwrap();
    let mut entries = vec![(
        "actor/actor-main.wisp".to_string(),
        wisp.join("actor/actor-main.wisp"),
    )];
    for dir in ["interpreter", "std"] {
        let mut names: Vec<String> = std::fs::read_dir(wisp.join(dir))
            .unwrap()
            .filter_map(|entry| entry.ok()?.file_name().into_string().ok())
            .filter(|name| name.ends_with(".wisp"))
            .collect();
        names.sort();
        for name in names {
            entries.push((format!("{dir}/{name}"), wisp.join(dir).join(&name)));
        }
    }
    let mut out = String::from("pub const ACTOR_SOURCES: &[(&str, &str)] = &[\n");
    for (path, file) in entries {
        out.push_str(&format!(
            "    ({path:?}, include_str!({:?})),\n",
            file.display().to_string()
        ));
    }
    out.push_str("];\n");
    let out_dir = PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
    std::fs::write(out_dir.join("actor_sources.rs"), out).unwrap();
}

/// Copy by rename, so a reader in this worktree never sees half a file. Leave an
/// identical file alone, so its mtime doesn't move.
fn publish(from: &Path, to: &Path) {
    let bytes = std::fs::read(from).unwrap();
    if std::fs::read(to).is_ok_and(|current| current == bytes) {
        return;
    }
    let temporary = to.with_extension(format!("wasm.{}", std::process::id()));
    std::fs::write(&temporary, &bytes).unwrap();
    std::fs::rename(&temporary, to).unwrap();
}

fn git_path(name: &str) -> Option<String> {
    let output = Command::new("git")
        .args(["rev-parse", "--path-format=absolute", "--git-path", name])
        .output()
        .ok()?;
    output
        .status
        .success()
        .then(|| String::from_utf8_lossy(&output.stdout).trim().to_string())
}

fn git_describe() -> Option<String> {
    let output = Command::new("git")
        .args(["describe", "--tags", "--always", "--dirty"])
        .output()
        .ok()?;
    if !output.status.success() {
        return None;
    }
    let version = String::from_utf8_lossy(&output.stdout).trim().to_string();
    if version.is_empty() {
        None
    } else {
        Some(version)
    }
}
