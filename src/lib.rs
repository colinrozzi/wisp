//! Granite, a typed S-expression language that compiles to WebAssembly.
//!
//! What is at this root is the API other projects build on
//! (docs/proposals/GRANITE-BOUNDARY.md):
//!
//! - [`compile`] a source file to a Pack package, or [`compile_keeping`] only the host
//!   interfaces it may import;
//! - evaluate source without compiling it: [`eval_source_with_host`], or a [`ReplSession`],
//!   with imported calls answered by a [`Host`].
//!
//! [`shared_syntax`] is what a reader of Wisp must read as Granite does. [`compiler`] is the
//! compiler itself. Its types follow the implementation, and change
//! with it.

pub mod compiler;
pub mod shared_syntax;

pub use compiler::{
    CompileArtifacts, Contracts, EmitOptions, EvalOptions, Host, NullHost, Outcome, ReplSession,
    Type, Value, compile, compile_keeping, eval_source, eval_source_entry_with_host,
    eval_source_with_host, eval_source_with_options,
};
