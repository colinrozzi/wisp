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

/// Compile `source` with the binary; the path of the `.wasm`.
fn compile(name: &str, source: &str) -> String {
    let dir = format!(
        "{}/cli-tests/{}",
        env!("CARGO_TARGET_TMPDIR"),
        std::process::id()
    );
    std::fs::create_dir_all(&dir).unwrap();
    let path = format!("{dir}/{name}.wisp");
    std::fs::write(&path, source).unwrap();
    let out = granite(&["compile", &path, &format!("{dir}/{name}")]);
    assert!(out.status.success(), "{}", stderr(&out));
    format!("{dir}/{name}.wasm")
}

fn stderr(out: &std::process::Output) -> String {
    String::from_utf8_lossy(&out.stderr).into_owned()
}

/// What a `granite run` that works prints.
fn run_ok(args: &[&str]) -> String {
    let args = [&["run"], args].concat();
    let out = granite(&args);
    assert!(out.status.success(), "{args:?}: {}", stderr(&out));
    String::from_utf8(out.stdout)
        .unwrap()
        .trim_end()
        .to_string()
}

/// What a `granite run` that is refused says.
fn run_err(args: &[&str]) -> String {
    let args = [&["run"], args].concat();
    let out = granite(&args);
    assert!(!out.status.success(), "{args:?} should fail");
    stderr(&out)
}

#[test]
fn test_cli_run_readme_factorial() {
    let sample = concat!(env!("CARGO_MANIFEST_DIR"), "/examples/prog.wisp");
    let wasm = compile("factorial", &std::fs::read_to_string(sample).unwrap());
    assert_eq!(run_ok(&[&wasm, "factorial", "5"]), "120");
    assert_eq!(run_ok(&[&wasm, "smaller", "-3", "2"]), "-3");
}

#[test]
fn test_cli_run_reads_arguments_by_type() {
    let wasm = compile(
        "types",
        r#"
(export (fn long ((x s64)) s64 (i64.add x 1s64)))
(export (fn half ((x f64)) f64 (f64.div x 2.0)))
(export (fn single ((x f32)) f32 x))
(export (fn byte ((x u8)) u8 x))
(export (fn wide ((x u64)) u64 x))
(export (fn flag ((x bool)) bool x))
(export (fn greet ((who string) (mark string)) string
  (string-append "hi " (string-append who mark))))
(export (fn mixed ((s string) (n s32) (x f64)) s32 (i32.add n (string-len s))))
"#,
    );
    for (args, printed) in [
        (&["long", "9000000000"][..], "9000000001"),
        (&["half", "-5"], "-2.5"),
        (&["single", "1.5"], "1.5"),
        (&["byte", "255"], "255"),
        (&["wide", "18446744073709551615"], "18446744073709551615"),
        (&["flag", "true"], "true"),
        (&["greet", "λ", "!"], "hi λ!"),
        (&["mixed", "abc", "4", "0.5"], "7"),
    ] {
        assert_eq!(run_ok(&[&[wasm.as_str()], args].concat()), printed);
    }
}

/// Results print as `granite eval` prints them, except that a string is bare.
#[test]
fn test_cli_run_prints_compound_results() {
    let wasm = compile(
        "results",
        r#"
(record point (x s32) (name string))
(variant shape (circle s32) (rect s32 s32) (dot))
(export (fn a-point () point (point 3 "p")))
(export (fn a-rect () shape (rect 2 3)))
(export (fn a-dot () shape (dot)))
(export (fn a-list () (list s32) (list-push (list-push (list-new s32) 1) 2)))
(export (fn a-some () (option s32) (some s32 42)))
(export (fn an-err () (result s32 string) (err s32 string "no")))
"#,
    );
    for (func, printed) in [
        ("a-point", r#"(point 3 "p")"#),
        ("a-rect", "(rect 2 3)"),
        ("a-dot", "(dot)"),
        ("a-list", "(1 2)"),
        ("a-some", "(some 42)"),
        ("an-err", r#"(err "no")"#),
    ] {
        assert_eq!(run_ok(&[&wasm, func]), printed);
    }
}

#[test]
fn test_cli_run_says_what_is_wrong() {
    let wasm = compile(
        "wrong",
        "(export (fn add ((a s32) (b s32)) s32 (i32.add a b)))
         (export (fn total ((xs (list s32))) s32 (list-len xs)))",
    );
    let err = run_err(&[&wasm, "ad", "1", "2"]);
    assert!(err.contains("no export 'ad'"), "{err}");
    assert!(err.contains("add(a: s32, b: s32) -> s32"), "{err}");

    let err = run_err(&[&wasm, "add", "1"]);
    assert!(err.contains("takes 2 arguments, got 1"), "{err}");
    assert!(err.contains("add(a: s32, b: s32) -> s32"), "{err}");

    let err = run_err(&[&wasm, "add", "1", "two"]);
    assert!(err.contains("argument 'b'"), "{err}");
    assert!(err.contains("'two' is not an s32"), "{err}");

    let err = run_err(&[&wasm, "total", "1"]);
    assert!(err.contains("argument 'xs'"), "{err}");
    assert!(err.contains("list<s32>"), "{err}");
}

#[test]
fn test_cli_run_with_dependency() {
    let lib = compile("lib", "(export (fn double ((x s32)) s32 (i32.mul x 2)))");
    let user = compile(
        "user",
        "(import math double ((x s32)) s32)
         (export (fn quadruple ((x s32)) s32 (double (double x))))",
    );
    let dep = format!("math={lib}");
    assert_eq!(run_ok(&[&user, "quadruple", "5", "--dep", &dep]), "20");
    let err = run_err(&[&user, "quadruple", "5"]);
    assert!(err.contains("--dep math="), "{err}");
}

/// An only parameter that is a tuple crosses between packages as one argument, whatever
/// the tuple holds (t-64f9d6).
#[test]
fn test_cli_import_passes_an_only_tuple_argument() {
    let lib = compile(
        "pairs",
        r#"(export (fn pair ((p tuple<string s32>)) tuple<string s32> p))
           (export (fn one ((p tuple<s32>)) tuple<s32> p))
           (export (fn nested ((p tuple<tuple<s32>>)) tuple<tuple<s32>> p))"#,
    );
    let user = compile(
        "pairs-user",
        r#"(import pairs pair ((p tuple<string s32>)) tuple<string s32>)
           (import pairs one ((p tuple<s32>)) tuple<s32>)
           (import pairs nested ((p tuple<tuple<s32>>)) tuple<tuple<s32>>)
           (export (fn use-pair ((s string)) tuple<string s32> (pair (tuple s 7))))
           (export (fn use-one ((n s32)) tuple<s32> (one (tuple n))))
           (export (fn use-nested ((n s32)) tuple<tuple<s32>> (nested (tuple (tuple n)))))"#,
    );
    let dep = format!("pairs={lib}");
    let run = |f, arg| run_ok(&[&user, f, arg, "--dep", &dep]);
    assert_eq!(run("use-pair", "a"), r#"("a" 7)"#);
    assert_eq!(run("use-one", "3"), "(3)");
    assert_eq!(run("use-nested", "3"), "((3))");
}

/// A dependency that refuses its input fails the import: its error text isn't a result.
#[test]
fn test_cli_dependency_refuses_its_input() {
    let lib = compile("strict", "(export (fn double ((x s32)) s32 (i32.mul x 2)))");
    let user = compile(
        "mistaken",
        r#"(import math double ((x string)) (result s32 string))
           (export (fn ask ((x string)) string
             (match (double x) ((ok n) "ok") ((err e) e))))"#,
    );
    let dep = format!("math={lib}");
    let said = run_ok(&[&user, "ask", "five", "--dep", &dep]);
    assert!(said.contains("host call failed"), "{said}");
}

/// A failed contract is reported in words, not as a backtrace, and `--contracts` and
/// `GRANITE_CONTRACTS` say which are checked.
#[test]
fn test_cli_contracts() {
    let source = "(export (fn half ((n s32)) s32
  (requires (> n 0))
  (ensures (r) (== (* 2 r) n))
  (i32.div_s n 2)))
(fn low () s32 (half -4))
(fn odd () s32 (half 5))";
    let requires = "contract failed: requires (> n 0) of 'half', at contracts.wisp:2:13";
    let ensures = "contract failed: ensures (== (* 2 r) n) of 'half', at contracts.wisp:3:16";
    let wasm = compile("contracts", source);
    let path = wasm.replace(".wasm", ".wisp");

    assert_eq!(run_ok(&[&wasm, "half", "5"]), "2");
    let err = run_err(&[&wasm, "half", "-4"]);
    assert!(err.contains(requires), "{err}");
    assert!(!err.contains("backtrace"), "{err}");

    let eval = |args: &[&str], env: &str| {
        let out = Command::new(env!("CARGO_BIN_EXE_granite"))
            .args([&["eval", &path, "--entry"], args].concat())
            .env("GRANITE_CONTRACTS", env)
            .output()
            .expect("run granite");
        String::from_utf8_lossy(&out.stdout).into_owned() + &stderr(&out)
    };
    assert!(eval(&["low"], "").contains(requires));
    assert_eq!(eval(&["odd"], ""), "2\n");
    assert!(eval(&["odd", "--contracts", "all"], "").contains(ensures));
    assert_eq!(eval(&["low", "--contracts", "off"], ""), "-2\n");
    // The variable has the last word.
    assert_eq!(eval(&["low", "--contracts", "all"], "off"), "-2\n");
    assert!(
        eval(&["low"], "some").contains("GRANITE_CONTRACTS: 'some' is not off, requires or all")
    );

    let checked = wasm.replace(".wasm", "-all");
    let out = granite(&["compile", &path, &checked, "--contracts", "all"]);
    assert!(out.status.success(), "{}", stderr(&out));
    let err = run_err(&[&format!("{checked}.wasm"), "half", "5"]);
    assert!(err.contains(ensures), "{err}");
}

/// `(tuple)` is the value of the type `unit`: a function that has nothing to give but
/// success, such as a Theater actor's init, answers `(ok unit string (tuple))`.
#[test]
fn test_cli_unit_value() {
    let source = r#"
(fn check ((n s32)) result<unit string>
  (if n (ok unit string (tuple)) (err unit string "zero")))
(fn nothing () unit (tuple))
(export (fn main () string
  (begin (nothing)
    (match (check 1) ((err why) why) ((ok _) "done")))))
(export check)
(export nothing)
"#;
    let wasm = compile("unit-value", source);
    assert_eq!(run_ok(&[&wasm, "main"]), "done");
    assert_eq!(run_ok(&[&wasm, "check", "1"]), "(ok ())");
    assert_eq!(run_ok(&[&wasm, "check", "0"]), "(err \"zero\")");
    assert_eq!(run_ok(&[&wasm, "nothing"]), "()");
    let out = granite(&["eval", &wasm.replace(".wasm", ".wisp")]);
    assert!(out.status.success(), "{}", stderr(&out));
    assert!(String::from_utf8_lossy(&out.stdout).contains("done"));
}
