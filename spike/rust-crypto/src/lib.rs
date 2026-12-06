//! Spike (experiment 0305): audited Rust crates as a Pack component that a Granite
//! module imports, composed into one wasm. sha256 (sha2) and ed25519 verify
//! (ed25519-dalek) over strings, so the spike measures composition, not encoding.
#![no_std]
extern crate alloc;

use alloc::string::String;
use alloc::vec::Vec;
use packr_guest::{export, pack_types};
use sha2::Digest;

packr_guest::setup_guest!();

pack_types! {
    exports {
        wisp:crypto/core.sha256-hex: func(data: string) -> string,
        wisp:crypto/core.verify: func(public-hex: string, sig-hex: string, msg: string) -> bool,
    }
}

fn hex(bytes: &[u8]) -> String {
    const H: &[u8; 16] = b"0123456789abcdef";
    let mut s = String::with_capacity(bytes.len() * 2);
    for b in bytes {
        s.push(H[(b >> 4) as usize] as char);
        s.push(H[(b & 15) as usize] as char);
    }
    s
}

fn unhex(s: &str) -> Option<Vec<u8>> {
    let v = |c: u8| match c {
        b'0'..=b'9' => Some(c - b'0'),
        b'a'..=b'f' => Some(c - b'a' + 10),
        _ => None,
    };
    let b = s.as_bytes();
    if b.len() % 2 != 0 {
        return None;
    }
    b.chunks(2).map(|p| Some(v(p[0])? << 4 | v(p[1])?)).collect()
}

#[export(name = "wisp:crypto/core.sha256-hex")]
fn sha256_hex(data: String) -> String {
    hex(&sha2::Sha256::digest(data.as_bytes()))
}

#[export(name = "wisp:crypto/core.verify")]
fn verify(public_hex: String, sig_hex: String, msg: String) -> bool {
    let (Some(public), Some(sig)) = (unhex(&public_hex), unhex(&sig_hex)) else {
        return false;
    };
    let (Ok(public), Ok(sig)) = (<[u8; 32]>::try_from(public), <[u8; 64]>::try_from(sig)) else {
        return false;
    };
    let Ok(key) = ed25519_dalek::VerifyingKey::from_bytes(&public) else {
        return false;
    };
    key.verify_strict(msg.as_bytes(), &ed25519_dalek::Signature::from_bytes(&sig)).is_ok()
}
