//! Compiled Wisp (docs/changes/WISP-COMPILER.md): a Wisp module emitted as Granite source,
//! which Granite compiles; and [`interpreter`], a local host for the interpreter written in
//! `wisp/interpreter/`.
//!
//! Of Granite this uses only what the crate has at its root, [`granite::compile`] and its
//! options (docs/proposals/GRANITE-BOUNDARY.md).

mod contract;
mod emit;
pub mod interpreter;
mod package;
mod read;

pub use package::{
    EmbeddedModule, PackagedModule, WispPackage, compiled_wisp_file, emit_wisp_module,
    wisp_embedded, wisp_package,
};
