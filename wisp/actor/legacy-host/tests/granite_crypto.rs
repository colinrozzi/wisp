//! granite-crypto in the Wisp actor (0305): composed in, never a host call, and pinned.

use std::path::Path;

fn actor_dir() -> &'static Path {
    Path::new(concat!(env!("CARGO_MANIFEST_DIR"), "/.."))
}

/// The rule in granite-crypto's README: it is linked in, never called through the host,
/// because hmac takes TOTP secrets and scrypt takes passwords, and every host call is on
/// the actor's chain. So the actor the daemon runs imports nothing from its interface.
#[test]
fn the_built_actor_imports_nothing_from_granite_crypto() {
    let actor = std::fs::read(actor_dir().join("actor.wasm")).unwrap();
    let imports = wisp_interpreter_actor::granite_crypto::crypto_imports(&actor).unwrap();
    assert!(imports.is_empty(), "the actor imports {imports:?}");
    // and composing it again finds nothing to link: it is already composed
    assert_eq!(
        wisp_interpreter_actor::granite_crypto::compose(
            actor.clone(),
            wisp_interpreter_actor::granite_crypto::COMPONENT
        )
        .unwrap(),
        actor
    );
}

fn pin() -> toml::Table {
    toml::from_str(&std::fs::read_to_string(actor_dir().join("granite-crypto.toml")).unwrap())
        .unwrap()
}

#[test]
fn the_component_is_the_pinned_release() {
    use sha2::Digest;
    let got: String = sha2::Sha256::digest(wisp_interpreter_actor::granite_crypto::COMPONENT)
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect();
    assert_eq!(got, pin()["sha256"].as_str().unwrap());
}

/// granite-crypto's locked crates (the pin's [crates]) are the versions legacy-host locks,
/// so the host's crypto (wisp-crypto's key verbs, and the reference verify the
/// differential test in tests/crypto.rs uses) and the composed one can't drift apart.
#[test]
fn granite_crypto_locks_the_same_crate_versions_as_legacy_host() {
    let lock: toml::Table = toml::from_str(
        &std::fs::read_to_string(concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.lock")).unwrap(),
    )
    .unwrap();
    let locked = |name: &str| -> Vec<String> {
        lock["package"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|p| p["name"].as_str() == Some(name))
            .map(|p| p["version"].as_str().unwrap().to_string())
            .collect()
    };
    let crates = pin()["crates"].as_table().unwrap().clone();
    assert!(crates.contains_key("ed25519-dalek") && crates.contains_key("curve25519-dalek"));
    for (name, version) in crates {
        assert_eq!(
            locked(&name),
            [version.as_str().unwrap()],
            "{name}: granite-crypto locks {version}, legacy-host's Cargo.lock differs"
        );
    }
}
