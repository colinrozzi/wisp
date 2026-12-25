//! The `granite` binary as someone who installed it runs it.

use std::process::Command;

fn granite(args: &[&str]) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_granite"))
        .args(args)
        .output()
        .expect("run granite")
}

#[test]
fn test_cli_calls_itself_granite() {
    let out = granite(&["--version"]);
    assert!(out.status.success());
    let version = String::from_utf8(out.stdout).unwrap();
    assert_eq!(
        version.trim(),
        concat!("granite ", env!("CARGO_PKG_VERSION"))
    );
}
