//! A type error names the file, line and column of the expression to blame, with the
//! same snippet other compile errors have (ticket t-79bf19).

use std::path::PathBuf;

use granite::compiler::{self, EmitOptions, NullHost, ReplSession};

/// Write `files` to a directory of `name`'s own and compile the first; its error.
fn compile_error(name: &str, files: &[(&str, &str)]) -> String {
    let dir = PathBuf::from(env!("CARGO_TARGET_TMPDIR"))
        .join(format!("type-errors-{}", std::process::id()))
        .join(name);
    std::fs::create_dir_all(&dir).unwrap();
    for (file, source) in files {
        std::fs::write(dir.join(file), source).unwrap();
    }
    compiler::compile(
        &dir.join(files[0].0),
        &dir.join("out"),
        EmitOptions::default(),
    )
    .expect_err("should not compile")
    .to_string()
}

/// `source`'s error blames the text between `«` and `»` (its start, and its line).
#[track_caller]
fn assert_blames(name: &str, marked: &str, message: &str) {
    let at = marked.find('«').expect("a « mark");
    let line = marked[..at].matches('\n').count() + 1;
    let column = marked[..at]
        .chars()
        .rev()
        .take_while(|c| *c != '\n')
        .count()
        + 1;
    let source = marked.replace(['«', '»'], "");
    let text = source.lines().nth(line - 1).unwrap();

    let err = compile_error(name, &[("main.wisp", &source)]);
    assert!(err.starts_with("error: "), "{err}");
    assert!(err.contains(message), "{err}");
    assert!(
        err.contains(&format!("main.wisp:{line}:{column}\n")),
        "expected {line}:{column} in {err}"
    );
    assert!(err.contains(&format!("{line} | {text}\n")), "{err}");
    assert!(
        err.contains(&format!("| {}^", " ".repeat(column - 1))),
        "{err}"
    );
}

#[test]
fn an_argument_of_the_wrong_type_is_blamed_itself() {
    assert_blames(
        "instr",
        "(export (fn main () s32\n  (i32.add 1 «2.0»)))",
        "argument type mismatch in 'i32.add': expected S32, got F64",
    );
    assert_blames(
        "call",
        "(fn twice ((x s32)) s32 (i32.mul x 2))\n\n(export (fn main () s32\n  (twice\n    «\"two\"»)))",
        "argument type mismatch calling 'twice': expected S32, got Str",
    );
}

#[test]
fn a_body_of_the_wrong_type_is_blamed_at_its_result() {
    assert_blames(
        "body",
        "(export (fn main () s32\n  (let (x 1)\n    (begin\n      x\n      «(i64.const 2)»))))",
        "function 'main' returns S32 but body has type S64",
    );
}

#[test]
fn branches_and_conditions_are_blamed() {
    assert_blames(
        "cond",
        "(export (fn main () s32\n  (if «1.0»\n    1\n    2)))",
        "if condition must be s32",
    );
    assert_blames(
        "branches",
        "(export (fn main () s32\n  (if 1\n    1\n    «2.0»)))",
        "if branches must return the same type",
    );
    assert_blames(
        "arms",
        "(export (fn main ((o (option s32))) s32\n  (match o\n    ((some n) n)\n    ((none) «\"none\"»))))",
        "match arms must return the same type",
    );
    assert_blames(
        "missing",
        "(export (fn main ((o (option s32))) s32\n  «(match o»\n    ((some n) n))))",
        "missing 'none' case",
    );
}

#[test]
fn data_of_the_wrong_type_is_blamed() {
    assert_blames(
        "record",
        "(record point (x s32) (y s32))\n(export (fn main () point\n  (point 1 «2.0»)))",
        "field 'y' of record 'point'",
    );
    assert_blames(
        "variant",
        "(variant shape (circle s32))\n(export (fn main () shape\n  (circle «\"r\"»)))",
        "payload type mismatch",
    );
    assert_blames(
        "list",
        "(export (fn main () (list s32)\n  (list-push (list-new s32)\n    «1.5»)))",
        "list-push value type mismatch",
    );
}

#[test]
fn a_misused_linear_binding_is_blamed() {
    assert_blames(
        "linear",
        "(export (fn main () s32\n  «(let (x : (lin s32) 1)»\n    2)))",
        "linear binding 'x' must be used exactly once",
    );
}

#[test]
fn an_error_in_an_included_file_names_that_file() {
    let main = "(include \"lib.wisp\")\n(export (fn main () s32 (helper)))\n; three\n; four";
    let err = compile_error(
        "included-type",
        &[
            ("main.wisp", main),
            (
                "lib.wisp",
                "; a library\n(fn helper () s32\n  (i32.add 1 2.0))",
            ),
        ],
    );
    assert!(err.contains("lib.wisp:3:14"), "{err}");
    assert!(err.contains("3 |   (i32.add 1 2.0))"), "{err}");

    // and so do the errors that already had a location
    let err = compile_error(
        "included-name",
        &[
            ("main.wisp", main),
            ("lib.wisp", "; a library\n(fn helper () s32\n  nope)"),
        ],
    );
    assert!(err.contains("unknown variable 'nope'"), "{err}");
    assert!(err.contains("lib.wisp:3:3"), "{err}");
    assert!(err.contains("3 |   nope)"), "{err}");

    // the file that includes it is still named for its own
    let err = compile_error(
        "including",
        &[
            (
                "main.wisp",
                "(include \"lib.wisp\")\n(export (fn main () s32\n  (helper 2.0)))",
            ),
            ("lib.wisp", "(fn helper ((x s32)) s32 x)"),
        ],
    );
    assert!(err.contains("main.wisp:3:11"), "{err}");
}

/// Its place is where it opens, wherever it closes (ticket t-4a59dc).
#[test]
fn a_multi_line_string_is_blamed_where_it_opens() {
    for (name, indent) in [
        ("closes-left", ""),
        ("closes-right", "                    "),
    ] {
        let marked = format!("(export (fn main () s32\n  (i32.add 1 «\"ab\ncd\n{indent}\"»)))");
        assert_blames(name, &marked, "argument type mismatch in 'i32.add'");

        // underlined to the end of the line it opens on
        let source = marked.replace(['«', '»'], "");
        let err = compile_error(name, &[("main.wisp", &source)]);
        assert!(err.contains(&format!("| {}^^^\n", " ".repeat(13))), "{err}");
    }
}

/// The lines after it are still counted from the top of the file.
#[test]
fn what_follows_a_multi_line_string_is_blamed_on_its_own_line() {
    assert_blames(
        "after-string",
        "(export (fn main () s32\n  (i32.add (string-len \"ab\ncd\n\")\n    «2.0»)))",
        "argument type mismatch in 'i32.add'",
    );
}

#[test]
fn a_generic_function_is_blamed_where_it_is_written() {
    assert_blames(
        "generic",
        "(fn pick ((x T) (y T)) T (where T)\n  (if «2.0» x y))\n(export (fn main () s32 (pick 1 2)))",
        "if condition must be s32",
    );
}

#[test]
fn a_macro_use_is_blamed_in_the_source() {
    let err = compile_error(
        "macro",
        &[(
            "main.wisp",
            "(defmacro inc (x) `(i32.add ,x 1))\n(export (fn main () s32\n  (inc 2.0)))",
        )],
    );
    assert!(err.contains("main.wisp:3:8"), "{err}");
}

#[test]
fn the_repl_and_eval_say_where_too() {
    let mut session = ReplSession::new();
    let err = session
        .feed("(i32.add 1 2.0)", &mut NullHost)
        .expect_err("a type error")
        .to_string();
    assert!(err.contains("<repl>:1:12"), "{err}");

    let err = compiler::eval_source("(fn test-func () s32\n  (i32.add 1 2.0))")
        .expect_err("a type error")
        .to_string();
    assert!(err.contains("<eval>:2:14"), "{err}");
}
