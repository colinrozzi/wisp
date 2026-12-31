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
    compose_all(actor, component, &[])
}

/// A compiled Wisp module's package for a bundle (compiled Wisp M2): its name, its wasm,
/// and the links from the actor's imports to its exports, (import module, import name,
/// export name).
pub struct CompiledPackage {
    pub name: String,
    pub wasm: Vec<u8>,
    pub links: Vec<(String, String, String)>,
}

/// [`compose`], with compiled Wisp packages composed in too, in one pass. Every package
/// is a non-entry component, so none of its exports is exported from the composite: they
/// are the actor's own code's to call, never an entry point (lux, #180 point 3).
pub fn compose_all(
    actor: Vec<u8>,
    component: &[u8],
    packages: &[CompiledPackage],
) -> Result<Vec<u8>> {
    let names = crypto_imports(&actor)?;
    if names.is_empty() && packages.is_empty() {
        return Ok(actor);
    }
    let mut components = vec![pack::compose::Component {
        name: "wisp".into(),
        wasm: actor,
        entry: true,
    }];
    let mut links: Vec<_> = names
        .iter()
        .map(|name| pack::compose::GraphLink {
            consumer: "wisp".into(),
            import_module: INTERFACE.into(),
            import_name: name.clone(),
            provider: "granite-crypto".into(),
            export_name: format!("{INTERFACE}.{name}"),
        })
        .collect();
    // a compiled package's own granite-crypto imports (M3: its sha256, verify), linked the
    // same way: computation stays composed in, never a host call. Merging drops an import
    // nothing calls and keeps each called one as its own import beside the actor's, so a
    // package gets a link for each crypto import its code calls (a link wires the next
    // still-unwired import of that name; every such link reaches the same export).
    let mut need_crypto = !names.is_empty();
    for p in packages {
        for name in called_crypto_imports(&p.wasm)? {
            need_crypto = true;
            links.push(pack::compose::GraphLink {
                consumer: p.name.clone(),
                import_module: INTERFACE.into(),
                import_name: name.clone(),
                provider: "granite-crypto".into(),
                export_name: format!("{INTERFACE}.{name}"),
            });
        }
    }
    if need_crypto {
        components.push(pack::compose::Component {
            name: "granite-crypto".into(),
            wasm: component.to_vec(),
            entry: false,
        });
    }
    for p in packages {
        components.push(pack::compose::Component {
            name: p.name.clone(),
            wasm: p.wasm.clone(),
            entry: false,
        });
        for (module, import, export) in &p.links {
            links.push(pack::compose::GraphLink {
                consumer: "wisp".into(),
                import_module: module.clone(),
                import_name: import.clone(),
                provider: p.name.clone(),
                export_name: export.clone(),
            });
        }
    }
    let composed = pack::compose::compose(components, &links)
        .context("composing the actor with granite-crypto and its compiled modules")?;
    let left = crypto_imports(&composed)?;
    if !left.is_empty() {
        bail!("the composed actor still imports {INTERFACE}: {left:?}");
    }
    Ok(composed)
}

/// The names `wasm` imports from [`INTERFACE`] and its exports can reach by calls (a
/// merge drops a function nothing reaches, and an import only it called).
fn called_crypto_imports(wasm: &[u8]) -> Result<Vec<String>> {
    let mut imports: Vec<Option<String>> = Vec::new();
    let mut calls: Vec<Vec<u32>> = Vec::new();
    let mut roots: Vec<u32> = Vec::new();
    for payload in wasmparser::Parser::new(0).parse_all(wasm) {
        match payload? {
            wasmparser::Payload::ImportSection(section) => {
                for import in section {
                    let import = import?;
                    if let wasmparser::TypeRef::Func(_) = import.ty {
                        imports.push((import.module == INTERFACE).then(|| import.name.to_string()));
                    }
                }
            }
            wasmparser::Payload::ExportSection(section) => {
                for export in section {
                    let export = export?;
                    if export.kind == wasmparser::ExternalKind::Func {
                        roots.push(export.index);
                    }
                }
            }
            wasmparser::Payload::StartSection { func, .. } => roots.push(func),
            wasmparser::Payload::ElementSection(section) => {
                for element in section {
                    if let wasmparser::ElementItems::Functions(funcs) = element?.items {
                        for f in funcs {
                            roots.push(f?);
                        }
                    }
                }
            }
            wasmparser::Payload::CodeSectionEntry(body) => {
                let mut out = Vec::new();
                let mut ops = body.get_operators_reader()?;
                while !ops.eof() {
                    match ops.read()? {
                        wasmparser::Operator::Call { function_index }
                        | wasmparser::Operator::ReturnCall { function_index }
                        | wasmparser::Operator::RefFunc { function_index } => {
                            out.push(function_index)
                        }
                        _ => {}
                    }
                }
                calls.push(out);
            }
            _ => {}
        }
    }
    let n = imports.len() as u32;
    let mut seen = std::collections::BTreeSet::new();
    let mut called = std::collections::BTreeSet::new();
    while let Some(f) = roots.pop() {
        if !seen.insert(f) {
            continue;
        }
        if f < n {
            if let Some(Some(name)) = imports.get(f as usize) {
                called.insert(name.clone());
            }
        } else if let Some(out) = calls.get((f - n) as usize) {
            roots.extend(out);
        }
    }
    Ok(called.into_iter().collect())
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
