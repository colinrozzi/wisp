//! `<>` types end to end: a program written with them compiles to the same bytes as the one
//! written with lists. What each reader does with them, case by case, is tested in
//! `src/compiler/type_syntax.rs`.
use granite::compiler::{self, ReplSession};
use granite::interpreter::Checker;
use std::path::Path;

fn compile(name: &str, source: &str) -> Result<Vec<u8>, String> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/type-syntax-tests")
        .join(std::process::id().to_string());
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join(format!("{name}.wisp"));
    std::fs::write(&path, source).unwrap();
    compiler::compile(&path, &dir.join(name), Default::default())
        .map(|out| std::fs::read(out.wasm).unwrap())
        .map_err(|e| e.to_string())
}

const LISTS: &str = r#"
(trait (Add T) (fn + ((a : T) (b : T)) : T))
(instance (Add s32) (fn + ((a : s32) (b : s32)) : s32 (i32.add a b)))
(variant (box T) (full T) (empty))
(record (pair A B) (first A) (second B))
(defmacro none-of (t) `(none ,t))

(fn map-go ((f : (-> T U)) (xs : (list T)) (i : s32) (out : (list U))) : (list U)
  (where T U)
  (if (i32.lt_s i (list-len xs))
    (map-go f xs (i32.add i 1) (list-push out (f (list-get xs i))))
    out))
(fn sum ((xs : (list T)) (i : s32) (acc : T)) : T
  (where (Add T))
  (if (i32.lt_s i (list-len xs)) (sum xs (i32.add i 1) (+ acc (list-get xs i))) acc))
(fn double ((x : s32)) : s32 (i32.mul x 2))
(fn first-or ((xs : (list (option s32))) (other : s32)) : s32
  (if (i32.eq (list-len xs) 0) other
    (match (list-get xs 0) ((some x) x) ((none) other))))
(export (fn total ((xs : (list s32))) : (result s32 string)
  (ok s32 string (sum (map-go double xs 0 (list-new s32)) 0 0))))
(export (fn pick ((xs : (list (option s32)))) : s32 (first-or xs 7)))
(export (fn nothing () : (option (list s32)) (none-of (list s32))))
"#;

const ANGLES: &str = r#"
(trait Add<T> (fn + ((a : T) (b : T)) : T))
(instance Add<s32> (fn + ((a : s32) (b : s32)) : s32 (i32.add a b)))
(variant box<T> (full T) (empty))
(record pair<A B> (first A) (second B))
(defmacro none-of (t) `(none ,t))

(fn map-go<T U> ((f : fn<T -> U>) (xs : list<T>) (i : s32) (out : list<U>)) : list<U>
  (if (i32.lt_s i (list-len xs))
    (map-go f xs (i32.add i 1) (list-push out (f (list-get xs i))))
    out))
(fn sum<T> ((xs : list<T>) (i : s32) (acc : T)) : T
  (where Add<T>)
  (if (i32.lt_s i (list-len xs)) (sum xs (i32.add i 1) (+ acc (list-get xs i))) acc))
(fn double ((x : s32)) : s32 (i32.mul x 2))
(fn first-or ((xs : list<option<s32>>) (other : s32)) : s32
  (if (i32.eq (list-len xs) 0) other
    (match (list-get xs 0) ((some x) x) ((none) other))))
(export (fn total ((xs : list<s32>)) : result<s32 string>
  (ok s32 string (sum (map-go double xs 0 (list-new s32)) 0 0))))
(export (fn pick ((xs : list<option<s32>>)) : s32 (first-or xs 7)))
(export (fn nothing () : option<list<s32>> (none-of list<s32>)))
"#;

#[test]
fn both_spellings_compile_to_the_same_bytes() {
    let lists = compile("lists", LISTS).unwrap();
    assert!(lists == compile("angles", ANGLES).unwrap());
}

#[test]
fn a_missing_close_shows_the_type_that_opened() {
    let error = compile(
        "missing",
        "(export (fn f ((xs list<s32)) s32\n  (list-len xs)))\n",
    )
    .unwrap_err();
    assert!(
        error.contains("missing '>': the type arguments of 'list<' are never closed"),
        "{error}"
    );
    assert!(error.contains("missing.wisp:1:20"), "{error}");
    let line = "1 | (export (fn f ((xs list<s32)) s32\n";
    let carets = "  |                    ^^^^^\n";
    assert!(error.contains(&format!("{line}{carets}")), "{error}");
}

#[test]
fn the_typed_repl_takes_them() {
    let mut session = ReplSession::new();
    let mut host = compiler::NullHost;
    session
        .feed(
            "(fn size ((xs list<option<s32>>)) s32 (list-len xs))",
            &mut host,
        )
        .unwrap();
    let out = session
        .feed(
            "(size (list-push (list-new option<s32>) (some s32 4)))",
            &mut host,
        )
        .unwrap();
    assert!(
        format!("{out:?}").contains("value: Int(1), ty: S32"),
        "{out:?}"
    );
}

/// `theater-repl check` finds a form's parts by reading its text again, and the reader
/// adds a where clause that isn't in the text.
#[test]
fn check_places_calls_after_type_parameters() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let out = root.join(format!(
        "target/type-syntax-tests/{}/check",
        std::process::id()
    ));
    let wasm = compiler::compile(
        &root.join("wisp/interpreter/check.wisp"),
        &out,
        Default::default(),
    )
    .unwrap()
    .wasm;
    let checker = Checker::from_wasm(&std::fs::read(wasm).unwrap()).unwrap();
    for (angles, lists) in [
        (
            "(fn f<T> ((xs list<T>)) s32\n  (+ 1 (f xs)))",
            "(fn f ((xs (list T))) s32 (where T)\n  (+ 1 (f xs)))",
        ),
        (
            "(fn f<T U> ((g : fn<T -> U>) (x : result<list<T> U>)) : s32\n  (where Convert<T U>)\n  (+ 1 (f g x)))",
            "(fn f ((g : (-> T U)) (x : (result (list T) U))) : s32\n  (where (Convert T U))\n  (+ 1 (f g x)))",
        ),
        (
            "(fn f<T U V> ((x T)) s32\n  (where Convert<T U>)\n  (+ 1 (f x)))",
            "(fn f ((x T)) s32\n  (where V (Convert T U))\n  (+ 1 (f x)))",
        ),
        (
            "(define (f x) (match x\n  (y (+ 1 (f (g result<a list<b> c>))))))",
            "(define (f x) (match x\n  (y (+ 1 (f (g (result a (list b) c)))))))",
        ),
    ] {
        let found = checker.check(angles).unwrap();
        assert!(found[0].contains("f calls itself"), "{angles}: {found:?}");
        assert_eq!(found, checker.check(lists).unwrap(), "{angles}");
    }
}
