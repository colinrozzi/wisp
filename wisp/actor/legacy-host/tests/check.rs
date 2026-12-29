//! `theater-repl check` through the real binary. What it finds is tested in the root
//! crate's tests/wisp_check.rs; this is the command: paths, output and exit status.

use std::path::{Path, PathBuf};
use std::process::Command;

fn work(test: &str, files: &[(&str, &[u8])]) -> PathBuf {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/check-test")
        .join(format!("{}-{test}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    for (name, text) in files {
        let path = dir.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
    dir
}

/// Exit status and stdout of `theater-repl check ARGS...` in `dir`.
fn check(dir: &Path, args: &[&str]) -> (i32, String) {
    let out = Command::new(env!("CARGO_BIN_EXE_theater-repl"))
        .arg("check")
        .args(args)
        .current_dir(dir)
        // no daemon to talk to: it must not need one
        .env("THEATER_REPL_PORT", "1")
        .output()
        .unwrap();
    (
        out.status.code().unwrap(),
        String::from_utf8(out.stdout).unwrap(),
    )
}

const GOOD: &[u8] = b"(define (loop n) (if (= n 0) 0 (loop (- n 1))))\n";
const SHORT: &[u8] = b"(define a 1)\n(define b (+ 1 2)\n";
const NESTS: &[u8] = b"(define (sum xs)\n  (if (null? xs) 0\n    (+ (car xs) (sum (cdr xs)))))\n";

#[test]
fn check_reports_both_kinds_and_fails_only_on_errors() {
    let dir = work(
        "files",
        &[
            ("good.wisp", GOOD),
            ("short.wisp", SHORT),
            ("nests.wisp", NESTS),
        ],
    );
    assert_eq!(check(&dir, &["good.wisp"]), (0, String::new()));
    let warning = "nests.wisp: warning: line 3, column 17: sum calls itself outside tail position; this fails past 4096 nested levels\n";
    assert_eq!(check(&dir, &["nests.wisp"]), (0, warning.into()));
    let error = "short.wisp: error: line 2, column 1: unclosed parenthesis: the one that opens here is never closed\n";
    assert_eq!(
        check(&dir, &["short.wisp", "good.wisp", "nests.wisp"]),
        (1, format!("{error}{warning}"))
    );
}

#[test]
fn check_reads_raw_strings() {
    let dir = work(
        "raw",
        &[
            ("page.wisp", b"(define page #\"<p id=\"a\">\\ (\n\"#)\n"),
            ("open.wisp", b"(define a 1)\n(define b #\"c\")\n"),
        ],
    );
    assert_eq!(check(&dir, &["page.wisp"]), (0, String::new()));
    let error = "open.wisp: error: line 2, column 11: unterminated raw string: no '\"#' closes the one that opens here (in the form at line 2, column 1)\n";
    assert_eq!(check(&dir, &["open.wisp"]), (1, error.into()));
}

#[test]
fn check_walks_directories_and_goes_on_past_an_unreadable_file() {
    let dir = work(
        "dirs",
        &[
            ("src/b.wisp", SHORT),
            ("src/a/latin.wisp", b"(define a \"\xe9\")"),
            ("src/notes.txt", b"((("),
            ("src/.git/c.wisp", SHORT),
        ],
    );
    let (status, out) = check(&dir, &["missing.wisp", "src"]);
    assert_eq!(status, 1);
    let lines: Vec<&str> = out.lines().collect();
    assert_eq!(lines.len(), 3, "{out}");
    assert!(lines[0].starts_with("missing.wisp: error: "), "{out}");
    assert_eq!(lines[1], "src/a/latin.wisp: error: not valid UTF-8");
    assert!(
        lines[2].starts_with("src/b.wisp: error: line 2, column 1:"),
        "{out}"
    );
}

#[test]
fn check_needs_a_path() {
    assert_eq!(check(Path::new("."), &[]).0, 2);
}
