//! granite-crypto in the Wisp actor. The interpreter's computation verbs (sha256, verify,
//! hmac-sha1, hmac-sha256, scrypt-hash, scrypt-check) import `granite:crypto/core.*`; this
//! composes the compiled interpreter with the granite-crypto component by Pack's `compose`,
//! into one multi-memory wasm where those calls are internal. They are never host calls, so
//! nothing records their inputs (passwords, TOTP secrets) on the actor's chain, and a built
//! actor that still imports the interface is refused (granite-crypto's README; experiment
//! 0305, doc/wisp-packages).
//!
//! build.rs composes the daemon's actor; `bundle` composes each package it builds. The
//! component is wisp/actor/granite-crypto.wasm, pinned by wisp/actor/granite-crypto.toml,
//! which build.rs checks.
use anyhow::{Context, Result, bail};

/// The interface the interpreter imports and the component exports.
pub const INTERFACE: &str = "granite:crypto/core";

/// The pinned component.
pub const COMPONENT: &[u8] = include_bytes!("../../granite-crypto.wasm");

/// `actor` (a compiled Wisp actor) with its `granite:crypto/core` imports linked to
/// `component`'s exports, as one wasm with no such import left. An actor that imports none
/// comes back as it is.
pub fn compose(actor: Vec<u8>, component: &[u8]) -> Result<Vec<u8>> {
    let names = crypto_imports(&actor)?;
    if names.is_empty() {
        return Ok(actor);
    }
    let components = vec![
        pack::compose::Component {
            name: "wisp".into(),
            wasm: actor,
            entry: true,
        },
        pack::compose::Component {
            name: "granite-crypto".into(),
            wasm: component.to_vec(),
            entry: false,
        },
    ];
    let links: Vec<_> = names
        .iter()
        .map(|name| pack::compose::GraphLink {
            consumer: "wisp".into(),
            import_module: INTERFACE.into(),
            import_name: name.clone(),
            provider: "granite-crypto".into(),
            export_name: format!("{INTERFACE}.{name}"),
        })
        .collect();
    let composed = pack::compose::compose(components, &links)
        .context("composing the actor with granite-crypto")?;
    let left = crypto_imports(&composed)?;
    if !left.is_empty() {
        bail!("the composed actor still imports {INTERFACE}: {left:?}");
    }
    Ok(composed)
}

/// The names `wasm` imports from [`INTERFACE`].
pub fn crypto_imports(wasm: &[u8]) -> Result<Vec<String>> {
    let mut names = Vec::new();
    for payload in wasmparser::Parser::new(0).parse_all(wasm) {
        if let wasmparser::Payload::ImportSection(imports) = payload? {
            for import in imports {
                let import = import?;
                if import.module == INTERFACE {
                    names.push(import.name.to_string());
                }
            }
        }
    }
    Ok(names)
}
