//! Spike (experiment 0305): compose the Granite consumer with the Rust crypto
//! provider into one multi-memory wasm with Pack's compose.
//!   spike-composer CONSUMER.wasm PROVIDER.wasm OUT.wasm
use pack::compose::{compose, Component, GraphLink};

fn main() -> anyhow::Result<()> {
    let a: Vec<String> = std::env::args().skip(1).collect();
    let components = vec![
        Component { name: "app".into(), wasm: std::fs::read(&a[0])?, entry: true },
        Component { name: "crypto".into(), wasm: std::fs::read(&a[1])?, entry: false },
    ];
    let link = |f: &str| GraphLink {
        consumer: "app".into(),
        import_module: "wisp:crypto/core".into(),
        import_name: f.into(),
        provider: "crypto".into(),
        export_name: format!("wisp:crypto/core.{f}"),
    };
    let out = compose(components, &[link("sha256-hex"), link("verify")])?;
    std::fs::write(&a[2], &out)?;
    println!("{} bytes", out.len());
    Ok(())
}
