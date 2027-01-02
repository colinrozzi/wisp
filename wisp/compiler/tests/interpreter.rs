use std::path::PathBuf;
use std::sync::OnceLock;

use wisp_compiler::interpreter::{Interpreter, InterpreterImage};

fn session() -> Interpreter {
    static IMAGE: OnceLock<InterpreterImage> = OnceLock::new();
    let image = IMAGE.get_or_init(|| {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        // On this test thread's default 2 MiB stack, as a library caller would:
        // compile brings its own stack (examples/interpreter.rs aborted without it).
        let package = granite::compile(
            &root.join("../interpreter/evaluator.wisp"),
            &root.join(format!(
                "target/interpreter-tests/{}/evaluator",
                std::process::id()
            )),
            granite::EmitOptions::default(),
        )
        .unwrap()
        .wasm;
        InterpreterImage::load(package).unwrap()
    });
    image.session().unwrap()
}

fn eval(session: &mut Interpreter, source: &str, expected: &str) {
    assert_eq!(session.evaluate(source).unwrap(), expected, "{source}");
}

#[test]
fn test_interpreter_unbound_names_say_what_to_write() {
    let mut s = session();
    for (source, expected) in [
        (
            "(print \"hi\")",
            "error: unbound symbol: print; the REPL shows each input's value, and (log \"text\") writes to the actor's log",
        ),
        (
            "(map car (list))",
            "error: unbound symbol: map; it is in the standard library: (require list \"std/list.wisp\")",
        ),
        (
            "(set! x 1)",
            "error: unbound symbol: set!; a binding can't be changed: keep state in a (global ...), a vector or a hash map",
        ),
        ("(first (list 1))", "error: unbound symbol: first; use car"),
        // Only whole names match, and other names say no more than before.
        ("(firs (list 1))", "error: unbound symbol: firs"),
        ("(prin 1)", "error: unbound symbol: prin"),
        ("nonesuch", "error: unbound symbol: nonesuch"),
        // A definition of one of these names is just a definition.
        ("(define print (lambda (x) x))", "#<closure>"),
        ("(print 3)", "3"),
        ("(let (map 4) map)", "4"),
    ] {
        eval(&mut s, source, expected);
    }
}

/// Every name the standard library provides points at the file that provides it.
#[test]
fn test_interpreter_unbound_library_names_name_their_file() {
    let mut s = session();
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    for module in ["list", "str", "result", "http"] {
        let source = std::fs::read_to_string(root.join(format!("../std/{module}.wisp"))).unwrap();
        let provided = source.split_once("(provide ").unwrap().1;
        let provided = provided.split_once(')').unwrap().0;
        assert!(provided.split_whitespace().count() > 5, "{provided}");
        for name in provided.split_whitespace() {
            eval(
                &mut s,
                name,
                &format!(
                    "error: unbound symbol: {name}; it is in the standard library: (require {module} \"std/{module}.wisp\")"
                ),
            );
        }
    }
}

#[test]
fn test_interpreter_persistent_bindings_and_isolated_sessions() {
    let mut a = session();
    eval(&mut a, "(define x 40)", "40");
    eval(&mut a, "(define add-x (lambda (y) (+ x y)))", "#<closure>");
    eval(&mut a, "(add-x 2)", "42");
    eval(&mut a, "(define x 10)", "10");
    eval(&mut a, "(add-x 2)", "12");
    eval(&mut a, "(define plus +)", "#<builtin +>");
    eval(&mut a, "(plus 20 22)", "42");
    let mut b = session();
    eval(&mut b, "x", "error: unbound symbol: x");
    eval(&mut a, "x", "10");
}

#[test]
fn test_interpreter_lexical_closures_do_not_share_call_bindings() {
    let mut s = session();
    eval(
        &mut s,
        "(define make-adder (lambda (x) (lambda (y) (+ x y))))",
        "#<closure>",
    );
    eval(&mut s, "(define add-two (make-adder 2))", "#<closure>");
    eval(&mut s, "(define add-ten (make-adder 10))", "#<closure>");
    eval(&mut s, "(add-two 40)", "42");
    eval(&mut s, "(add-ten 2)", "12");
    eval(&mut s, "(let (x 1000) (add-two 40))", "42");
    eval(&mut s, "(let (x 1) (begin (let (x 2) x) x))", "1");
    eval(
        &mut s,
        "(define get-x (let (x 7) (lambda () x)))",
        "#<closure>",
    );
    eval(&mut s, "(define x 99)", "99");
    eval(&mut s, "(get-x)", "7");
    eval(&mut s, "((lambda (f) (f 40)) add-two)", "42");
}

#[test]
fn test_interpreter_recursion_conditionals_and_recovery() {
    let mut s = session();
    eval(&mut s, "(step-limit 1000000)", "20000000");
    eval(
        &mut s,
        "(define fact (lambda (n) (if (= n 0) 1 (* n (fact (- n 1))))))",
        "#<closure>",
    );
    eval(&mut s, "(fact 6)", "720");
    eval(&mut s, "(if 1 42 missing)", "42");
    eval(&mut s, "(if nil missing 42)", "42");
    eval(&mut s, "(if '() missing 42)", "42");
    eval(
        &mut s,
        "(define forever (lambda () (forever)))",
        "#<closure>",
    );
    // An infinite TAIL loop no longer grows nesting depth (it's flat under TCO),
    // so it's caught by the step budget, not the nesting guard.
    eval(
        &mut s,
        "(forever)",
        "error: evaluation step limit (in forever, module main)",
    );
    eval(&mut s, "(fact 5)", "120");
    eval(
        &mut s,
        "(define tree (lambda (n) (if (= n 0) 1 (+ (tree (- n 1)) (tree (- n 1))))))",
        "#<closure>",
    );
    eval(
        &mut s,
        "(tree 20)",
        "error: evaluation step limit (in tree, module main)",
    );
    eval(&mut s, "(fact 4)", "24");
}

#[test]
fn test_interpreter_data_and_reader() {
    let mut s = session();
    for (source, expected) in [
        ("; comment\n(+ 20 22) ; trailing", "42"),
        ("-2147483648", "-2147483648"),
        ("2147483647", "2147483647"),
        ("(+ 2147483647 1)", "-2147483648"),
        (r#""hello, λ 🌍\n\t\r\"\\""#, r#""hello, λ 🌍\n\t\r\"\\""#),
        ("'(1 hello (2 3))", "(1 hello (2 3))"),
        ("(cons 1 (list 2 3))", "(1 2 3)"),
        ("(car '(7 8))", "7"),
        ("(cdr '(7 8))", "(8)"),
        ("(begin 1 2 3)", "3"),
        ("1 2 3", "3"),
        ("(begin)", "()"),
        ("", "()"),
        ("; only comment", "()"),
    ] {
        eval(&mut s, source, expected);
    }
    // List operations must not modify quoted data retained across inputs.
    eval(&mut s, "(define xs '(2 3))", "(2 3)");
    eval(&mut s, "(cons 1 xs)", "(1 2 3)");
    eval(&mut s, "xs", "(2 3)");
}

#[test]
fn test_interpreter_length_null_and_error() {
    let mut s = session();
    for (source, expected) in [
        ("(length '(1 2 3))", "3"),
        ("(length nil)", "0"),
        ("(length (list-push (list-new s32) 7))", "1"),
        ("(null? nil)", "true"),
        ("(null? '())", "true"),
        ("(null? (list 1))", "false"),
        ("(null? (list-new string))", "true"),
        ("(error \"boom\")", "error: boom"),
        ("(error 'oops)", "error: oops"),
        ("(+ 1 (error \"inner\"))", "error: inner"),
        ("(length 5)", "error: length expects a list"),
        ("(null? \"x\")", "error: null? expects a list"),
        ("(length)", "error: length expects one argument"),
    ] {
        eval(&mut s, source, expected);
    }
    // A recursive walk over a list, the case that was awkward without null?.
    eval(
        &mut s,
        "(define sum (lambda (xs) (if (null? xs) 0 (+ (car xs) (sum (cdr xs))))))",
        "#<closure>",
    );
    eval(&mut s, "(sum '(10 20 12))", "42");
    // car/cdr also walk typed lists, keeping the element type on the tail.
    eval(
        &mut s,
        "(sum (list-push (list-push (list-new s32) 40) 2))",
        "42",
    );
    eval(
        &mut s,
        "(cdr (list-push (list-push (list-new s32) 1) 2))",
        "#<list s32 (2)>",
    );
    // Byte lists, as on-message delivers them.
    eval(
        &mut s,
        "(define count (lambda (xs) (if (null? xs) 0 (+ 1 (count (cdr xs))))))",
        "#<closure>",
    );
    eval(&mut s, "(count (string->bytes \"hello\"))", "5");
    eval(
        &mut s,
        "(car (list-new s32))",
        "error: car/cdr expects a nonempty list",
    );
    eval(
        &mut s,
        "(define head (lambda (xs) (if (null? xs) (error \"head of empty list\") (car xs))))",
        "#<closure>",
    );
    eval(
        &mut s,
        "(head nil)",
        "error: head of empty list (in head, module main)",
    );
    // The bare (help) catalog points at them, so a cold session can find them.
    let help = s.evaluate("(help)").unwrap();
    assert!(
        help.contains("(length xs) (null? xs) (cons x quoted-xs)"),
        "{help}"
    );
    assert!(help.contains("(error msg)"), "{help}");
}

#[test]
fn test_interpreter_and_or_cond_not() {
    let mut s = session();
    for (source, expected) in [
        ("(and)", "true"),
        ("(or)", "false"),
        // and/or return the value that decided, not a boolean.
        ("(and 1 2 3)", "3"),
        ("(and 1 0 3)", "0"),
        ("(or 0 false 5)", "5"),
        ("(or 0 false)", "false"),
        ("(or '() 7)", "7"),
        // Short-circuit: the rest is never evaluated.
        ("(and 0 (error \"evaluated\"))", "0"),
        ("(or 1 (error \"evaluated\"))", "1"),
        ("(and 1 (error \"reached\"))", "error: reached"),
        ("(not 0)", "true"),
        ("(not 5)", "false"),
        ("(not '())", "true"),
        ("(not false)", "true"),
        ("(not)", "error: not expects one argument"),
        // cond: first true test wins; else is the fallback; no match gives ().
        ("(cond (0 1) (2 3))", "3"),
        ("(cond (0 1) (else 4))", "4"),
        ("(cond (0 1))", "()"),
        ("(cond)", "()"),
        ("(cond ((+ 1 1)))", "2"),
        ("(cond (1 (+ 1 1) (+ 2 2)))", "4"),
        ("(cond (0 (error \"evaluated\")) (else 9))", "9"),
        (
            "(cond (else 1) (1 2))",
            "error: cond else must be the last clause",
        ),
        (
            "(cond 5)",
            "error: cond expects clauses like (test body ...)",
        ),
        (
            "(cond ())",
            "error: cond expects clauses like (test body ...)",
        ),
    ] {
        eval(&mut s, source, expected);
    }
    eval(
        &mut s,
        "(define sign (lambda (n) (cond ((< n 0) -1) ((= n 0) 0) (else 1))))",
        "#<closure>",
    );
    eval(&mut s, "(list (sign -5) (sign 0) (sign 8))", "(-1 0 1)");
    // The last and/or operand and the chosen cond body are tail positions, so a
    // loop through them runs far past the 4096-deep non-tail nesting guard.
    eval(
        &mut s,
        "(define down (lambda (n) (cond ((= n 0) 0) (else (down (- n 1))))))",
        "#<closure>",
    );
    eval(&mut s, "(down 10000)", "0");
    eval(
        &mut s,
        "(define all (lambda (n) (or (= n 0) (and (< 0 n) (all (- n 1))))))",
        "#<closure>",
    );
    eval(&mut s, "(all 10000)", "1");
    // A session's own not (as lib code defines) still wins over the builtin.
    eval(&mut s, "(define not (lambda (b) (if b 0 1)))", "#<closure>");
    eval(&mut s, "(not 0)", "1");
    // and/or/cond are keywords a binding shadows, local or top-level, so code that
    // already defines a function by one of these names keeps calling it.
    eval(
        &mut s,
        "((lambda (cond) (cond 4)) (lambda (x) (+ x 1)))",
        "5",
    );
    eval(&mut s, "(cond (0 1) (else 2))", "2");
    eval(&mut s, "(define or (lambda (a b) 99))", "#<closure>");
    eval(&mut s, "(or 1 2)", "99");
    let help = s.evaluate("(help)").unwrap();
    assert!(
        help.contains("(cond (test body ...) ... (else body ...)) (and a ...) (or a ...) (not x)"),
        "{help}"
    );
}

#[test]
fn test_interpreter_non_tail_nesting() {
    let mut s = session();
    // Ordinary non-tail recursion over a few thousand levels works (the guard
    // was 128 before the hosts' wasm stack went to 8 MiB).
    eval(
        &mut s,
        "(define count (lambda (n) (if (= n 0) 0 (+ 1 (count (- n 1))))))",
        "#<closure>",
    );
    eval(&mut s, "(count 3000)", "3000");
    // Past the guard it is a clean error, not a stack overflow, and the session
    // keeps its definitions.
    let out = s.evaluate("(count 100000)").unwrap();
    assert!(out.contains("evaluation nesting limit"), "{out}");
    eval(&mut s, "(count 10)", "10");
}

#[test]
fn test_interpreter_parse_errors_have_locations() {
    let mut s = session();
    for (source, expected) in [
        (
            "(define x\n  (+ 1 2)",
            "error: line 1, column 1: unclosed parenthesis: the one that opens here is never closed",
        ),
        // The innermost list that runs to the end is reported, with its top-level form.
        (
            "(define a 1)\n(define f (lambda (x)\n  (+ x 1)",
            "error: line 2, column 11: unclosed parenthesis: the one that opens here is never closed (in the form at line 2, column 1)",
        ),
        (
            "1 2\n  )",
            "error: line 2, column 3: unexpected closing parenthesis",
        ),
        (
            "(define s\n \"abc)",
            "error: line 2, column 2: unterminated string: the one that opens here is never closed (in the form at line 1, column 1)",
        ),
        (
            "(list \"a\\qb\")",
            "error: line 1, column 9: unknown string escape (in the form at line 1, column 1)",
        ),
    ] {
        eval(&mut s, source, expected);
    }
}

#[test]
fn test_interpreter_list_functions_take_untyped_lists() {
    let mut s = session();
    for (source, expected) in [
        ("(list-len (list 1 2 3))", "3"),
        ("(list-len '(a b))", "2"),
        ("(list-len nil)", "0"),
        ("(list-get (list 10 20) 1)", "20"),
        ("(list-get '(x y) 0)", "x"),
        ("(list-get (list 1) 5)", "error: list index out of bounds"),
        ("(list-get (list 1) \"0\")", "error: list index must be s32"),
        ("(list-push (list 1 2) 3)", "(1 2 3)"),
        // No element type: any value may join an untyped list.
        ("(list-push (list 1) \"two\")", "(1 \"two\")"),
        ("(list-len 5)", "error: expected a list"),
        // Typed lists keep their element check.
        ("(list-push (list-new s32) \"x\")", "error: expected s32"),
    ] {
        eval(&mut s, source, expected);
    }
    // list-push on an untyped list returns a new list; the old one, which may be
    // a quoted literal in some function's body, is unchanged.
    eval(&mut s, "(define xs '(1 2))", "(1 2)");
    eval(&mut s, "(list-push xs 3)", "(1 2 3)");
    eval(&mut s, "xs", "(1 2)");
    eval(
        &mut s,
        "(define build (lambda (n) (list-push '(0) n)))",
        "#<closure>",
    );
    eval(&mut s, "(build 1)", "(0 1)");
    eval(&mut s, "(build 2)", "(0 2)");
    let help = s.evaluate("(help)").unwrap();
    assert!(help.contains("list-push returns the new list"), "{help}");
}

#[test]
fn test_interpreter_errors_preserve_existing_definitions() {
    let mut s = session();
    eval(&mut s, "(define x 42)", "42");
    for source in [
        "(",
        ")",
        "'",
        "\"unterminated",
        "\"bad\\q\"",
        "2147483648",
        "-2147483649",
        "1.5.0",
        "123abc",
        "(if 1)",
        "(define)",
        "(define 7 8)",
        "(define x missing)",
        "(define x (/ 1 0))",
        "(let (a) a)",
        "(let (1 2) 3)",
        "(let bad 3)",
        "(lambda (x x) x)",
        "(lambda (1) 2)",
        "(lambda x x)",
        "(lambda ())",
        "((lambda (a) a))",
        "(3 4)",
        "(+ 1)",
        "(+ 1 \"x\")",
        "(/ -2147483648 -1)",
        "(car nil)",
        "(cdr 1)",
        "(cons 1 2)",
        "(let (a 1) (define x 0))",
        "(define x (define other 1))",
        // Read all forms before evaluation; a malformed batch publishes nothing.
        "(define x 0) (",
    ] {
        let output = s.evaluate(source).unwrap();
        assert!(output.starts_with("error: "), "{source}: {output}");
        eval(&mut s, "x", "42");
    }
    // Successful preceding forms stay committed if a later evaluation fails.
    eval(
        &mut s,
        "(define y 7) missing",
        "error: unbound symbol: missing",
    );
    eval(&mut s, "y", "7");
    let deep = format!("{}0{}", "(".repeat(66), ")".repeat(66));
    eval(
        &mut s,
        &deep,
        "error: line 1, column 66: reader nesting limit (in the form at line 1, column 1)",
    );
    eval(&mut s, &" ".repeat(4097), "error: input exceeds 4096 bytes");
    eval(&mut s, "x", "42");
}

#[test]
fn test_interpreter_bool_literals_and_conditionals() {
    let mut s = session();
    // Reader -> value -> printer round-trip for the new bool type.
    eval(&mut s, "true", "true");
    eval(&mut s, "false", "false");
    // bool works as an `if` condition (not just s32 truth).
    eval(&mut s, "(if true 1 2)", "1");
    eval(&mut s, "(if false 1 2)", "2");
    // bound and returned like any other value.
    eval(&mut s, "(define flag true)", "true");
    eval(&mut s, "(if flag 100 200)", "100");
    // Scheme's spelling reads as the same values.
    eval(&mut s, "(list #t #f)", "(true false)");
    eval(&mut s, "'(#t #f)", "(true false)");
    eval(&mut s, "(if #f 1 2)", "2");
    eval(&mut s, "(not #t)", "false");
}

#[test]
fn test_interpreter_arithmetic_takes_several_numbers() {
    let mut s = session();
    for (source, expected) in [
        ("(+ 1 2 3)", "6"),
        ("(- 10 1 2)", "7"),
        ("(* 2 3 4 5)", "120"),
        ("(/ 100 5 2)", "10"),
        ("(+ 1s64 2s64 3s64)", "6s64"),
        ("(+ 0.5 0.25 0.25)", "1f64"),
        ("(+ 1u64 2u64 3u64)", "6u64"),
        ("(define add +)", "#<builtin +>"),
        ("(add 1 2 3 4)", "10"),
        ("(/ 1 0 2)", "error: division by zero"),
        (
            "(+ 1 2 3s64)",
            "error: expected matching integer types, got s32 and s64; give a literal the type, like 1000u64, or cast with (s64 x)",
        ),
        (
            "(+ 1 2 \"x\")",
            "error: expected matching integer types, got s32 and string; give a literal the type, like 1000u64, or cast with (s64 x)",
        ),
        ("(+ 1)", "error: + expects two or more numbers"),
        ("(-)", "error: - expects two or more numbers"),
        ("(= 1 1 1)", "error: expected two arguments"),
        ("(< 1 2 3)", "error: expected two arguments"),
    ] {
        eval(&mut s, source, expected);
    }
}

#[test]
fn test_interpreter_u64_literals() {
    let mut s = session();
    eval(&mut s, "0u64", "0u64");
    eval(&mut s, "11u64", "11u64");
    eval(&mut s, "(define timeout 5000u64)", "5000u64");
    eval(&mut s, "(if 0u64 1 2)", "2");
    eval(&mut s, "(if 3u64 1 2)", "1");
}

#[test]
fn test_interpreter_results_are_valid_utf8() {
    let mut s = session();
    for (source, expected) in [
        // Bytes outside a well-formed sequence print as \xHH.
        (
            "(bytes->string (list 255 0 200 13 10))",
            r#""\xff\0\xc8\r\n""#,
        ),
        // Valid sequences of every length stay as they are, at the limits too.
        (
            "(bytes->string (list 65 194 128 239 191 191 240 144 128 128 244 143 191 191))",
            "\"A\u{80}\u{ffff}\u{10000}\u{10ffff}\"",
        ),
        // Overlong forms, surrogates, past U+10FFFF, a lone continuation byte.
        ("(bytes->string (list 192 128))", r#""\xc0\x80""#),
        ("(bytes->string (list 224 128 128))", r#""\xe0\x80\x80""#),
        ("(bytes->string (list 237 160 128))", r#""\xed\xa0\x80""#),
        (
            "(bytes->string (list 240 128 128 128))",
            r#""\xf0\x80\x80\x80""#,
        ),
        (
            "(bytes->string (list 244 144 128 128))",
            r#""\xf4\x90\x80\x80""#,
        ),
        ("(bytes->string (list 245))", r#""\xf5""#),
        ("(bytes->string (list 128))", r#""\x80""#),
        // A sequence cut off by the end of the string, and by another character.
        ("(bytes->string (list 226 130))", r#""\xe2\x82""#),
        ("(bytes->string (list 226 65 195 169))", "\"\\xe2A\u{e9}\""),
        // What is printed reads back as the same bytes.
        (
            r#"(string->bytes "\xff\xc8")"#,
            "#<list u8 (#<u8 255> #<u8 200>)>",
        ),
    ] {
        eval(&mut s, source, expected);
    }
    // Long output neither grows the stack nor takes quadratic time.
    eval(
        &mut s,
        r#"(define grow (lambda (t n) (if (= n 0) t (grow (string-append t t) (- n 1)))))"#,
        "#<closure>",
    );
    let long = s.evaluate(r#"(grow "\xff" 20)"#).unwrap();
    assert_eq!(long.len(), 2 + 4 * (1 << 20));
    assert!(long.starts_with(r#""\xff\xff"#));
}

#[test]
fn test_interpreter_control_character_escapes() {
    let mut s = session();
    for (source, expected) in [
        // \e is ESC (27), \0 is NUL, \xHH is any byte; each reads as one byte.
        (r#"(string->bytes "\e")"#, "#<list u8 (#<u8 27>)>"),
        (r#"(string->bytes "\0")"#, "#<list u8 (#<u8 0>)>"),
        (
            r#"(string->bytes "\x41\x7f\xff\x00")"#,
            "#<list u8 (#<u8 65> #<u8 127> #<u8 255> #<u8 0>)>",
        ),
        (r#"(string->bytes "\xAb")"#, "#<list u8 (#<u8 171>)>"),
        (r#"(string-len "\e[31mred\e[0m")"#, "12"),
        (r#"(string=? "\e" "\x1b")"#, "1"),
        (r#"(string-ref "a\0b" 2)"#, "98"),
        // The printer writes control bytes as escapes, so its output reads back.
        (r#""\e[1m\0\x01\x7f""#, r#""\e[1m\0\x01\x7f""#),
        (r#"(bytes->string (string->bytes "\x1B"))"#, r#""\e""#),
        // A malformed escape is a reader error.
        (
            r#""\x4""#,
            "error: line 1, column 2: \\x escape needs two hex digits (in the form at line 1, column 1)",
        ),
        (
            r#""\xg1""#,
            "error: line 1, column 2: \\x escape needs two hex digits (in the form at line 1, column 1)",
        ),
        (
            r#""\x"#,
            "error: line 1, column 2: \\x escape needs two hex digits (in the form at line 1, column 1)",
        ),
        (
            r#""\q""#,
            "error: line 1, column 2: unknown string escape (in the form at line 1, column 1)",
        ),
    ] {
        eval(&mut s, source, expected);
    }
}

/// (bytes-slice data start end) and (bytes-concat parts), ticket t-fd7df3.
#[test]
fn test_interpreter_bytes_slice_and_concat() {
    let mut s = session();
    eval(&mut s, r#"(define b (string->bytes "h\xffllo")) 1"#, "1");
    // The same bytes as a typed list, which packed bytes are equal to.
    eval(
        &mut s,
        "(define t (list-push (bytes-slice b 0 4) 111)) (equal? t b)",
        "1",
    );
    let range = "error: bytes-slice bounds out of range";
    for data in ["b", "t"] {
        for (source, expected) in [
            ("(bytes-slice X 1 3)", "#<list u8 (#<u8 255> #<u8 108>)>"),
            ("(bytes-slice X 0 0)", "#<list u8 ()>"),
            ("(bytes-slice X 5 5)", "#<list u8 ()>"),
            ("(equal? (bytes-slice X 0 5) b)", "1"),
            (
                "(bytes->string (bytes-concat (list X (bytes-slice X 2 2) (bytes-slice X 4 5))))",
                r#""h\xfflloo""#,
            ),
            ("(bytes-slice X 0 6)", range),
            ("(bytes-slice X 6 6)", range),
            ("(bytes-slice X -1 2)", range),
            ("(bytes-slice X 3 2)", range),
            ("(bytes-slice X -2147483648 2147483647)", range),
            (
                "(bytes-slice X 0 1s64)",
                "error: bytes-slice expects s32 bounds",
            ),
            (
                "(bytes-slice X 0)",
                "error: bytes-slice expects (bytes-slice data start end)",
            ),
            (
                "(bytes-concat (list X \"text\"))",
                "error: bytes-concat expects a list of list<u8>, but item 1 isn't one",
            ),
            // The bytes themselves, not a list of them.
            (
                "(bytes-concat X)",
                "error: bytes-concat expects a list of list<u8>, but item 0 isn't one",
            ),
            (
                "(bytes-concat X X)",
                "error: bytes-concat expects one argument, a list of list<u8>",
            ),
        ] {
            eval(&mut s, &source.replace('X', data), expected);
        }
    }
    for (source, expected) in [
        ("(bytes-concat (list))", "#<list u8 ()>"),
        ("(bytes-concat (list-new (list u8)))", "#<list u8 ()>"),
        (
            "(equal? (bytes-concat (list-push (list-new (list u8)) b)) b)",
            "1",
        ),
        (
            "(bytes-concat \"text\")",
            "error: bytes-concat expects one argument, a list of list<u8>",
        ),
        (
            "(bytes-slice \"text\" 0 1)",
            "error: bytes-slice expects a list<u8>",
        ),
        (
            "(bytes-slice (list-push (list-new s32) 1) 0 1)",
            "error: bytes-slice expects a list<u8>",
        ),
        // A builtin is a value.
        (
            "(define join bytes-concat) (length (join (list b b)))",
            "10",
        ),
    ] {
        eval(&mut s, source, expected);
    }
}

/// `#"..."#` is the text between the quotes, exactly (t-898007).
#[test]
fn test_interpreter_raw_strings() {
    let mut s = session();
    for (source, expected) in [
        (r###"#""#"###, r#""""#),
        (r###"#"name = "x""#"###, r#""name = \"x\"""#),
        (r###"#"\n \q \"#"###, r#""\\n \\q \\""#),
        (r###"(string-len #"\xff"#)"###, "4"),
        (
            "#\"<p class=\"a\">\n  hi\n</p>\"#",
            r#""<p class=\"a\">\n  hi\n</p>""#,
        ),
        (r###"##"a "# b"##"###, r##""a \"# b""##),
        // An ordinary string from there on.
        (r###"(string=? #"a"b"# "a\"b")"###, "1"),
        (r###"'(#"a"# #"b"#)"###, r#"("a" "b")"#),
        // The other things a `#` starts.
        ("(list #t #f)", "(true false)"),
        ("(lambda (x) x)", "#<closure>"),
        (
            r###"(define-syntax q (syntax-case-lambda (stx) ((_ x) #'(list x #"""#)))) (q 1)"###,
            r#"(1 "\"")"#,
        ),
        (
            "(define a 1)\n(define s\n  #\"abc\n\")",
            "error: line 3, column 3: unterminated raw string: no '\"#' closes the one that opens here (in the form at line 2, column 1)",
        ),
        (
            "##\"abc\"#",
            "error: line 1, column 1: unterminated raw string: no '\"##' closes the one that opens here",
        ),
    ] {
        eval(&mut s, source, expected);
    }
}

#[test]
fn test_interpreter_bytes_string_bridge() {
    let mut s = session();
    // string->bytes yields a u8 byte list; the byte codes are UTF-8 of "Hi".
    eval(
        &mut s,
        "(string->bytes \"Hi\")",
        "#<list u8 (#<u8 72> #<u8 105>)>",
    );
    // bytes->string is the inverse: the round-trip returns the original string.
    eval(
        &mut s,
        "(bytes->string (string->bytes \"hello\"))",
        "\"hello\"",
    );
    // An empty string round-trips too.
    eval(&mut s, "(bytes->string (string->bytes \"\"))", "\"\"");
    // Arity and type errors are reported, not panics.
    eval(
        &mut s,
        "(bytes->string \"nope\")",
        "error: bytes->string expects a byte list",
    );
    eval(
        &mut s,
        "(string->bytes 42)",
        "error: string->bytes expects a string",
    );
}

#[test]
fn test_interpreter_modules_encapsulate_definitions() {
    let mut s = session();
    // A module's forms evaluate; the whole form yields the empty value.
    eval(
        &mut s,
        "(module m (provide double) (define double (lambda (x) (+ x x))))",
        "()",
    );
    // Its definitions do NOT leak into the requiring (main) module.
    eval(&mut s, "double", "error: unbound symbol: double");

    // Main's own definitions persist across a module form.
    eval(&mut s, "(define x 40)", "40");
    eval(&mut s, "(module n (define y 99))", "()");
    eval(&mut s, "x", "40");
    eval(&mut s, "y", "error: unbound symbol: y");
}

#[test]
fn test_interpreter_modules_isolate_from_main() {
    let mut s = session();
    eval(&mut s, "(define shared 7)", "7");
    // A module cannot see main's bindings: referencing one is unbound, and the
    // error restores the main module context rather than corrupting it.
    eval(
        &mut s,
        "(module m (define probe shared))",
        "error: in (define probe shared): unbound symbol: shared",
    );
    eval(&mut s, "shared", "7");
}

#[test]
fn test_interpreter_provide_requires_symbols() {
    let mut s = session();
    eval(
        &mut s,
        "(module m (provide 5))",
        "error: in (provide 5): provide expects symbols or (contract-out ...)",
    );
    // provide is top-level only: inside a called lambda body (top = 0) it errors.
    eval(
        &mut s,
        "((lambda () (provide f)))",
        "error: provide is only supported at top level (in a lambda, module main)",
    );
}

#[test]
fn test_interpreter_require_binds_provided_names() {
    let mut s = session();
    // A module defined in-session registers itself; require binds its provides.
    eval(
        &mut s,
        "(module math (provide square) (define square (lambda (x) (* x x))) (define secret 42))",
        "()",
    );
    // Before require, main cannot see the module's names.
    eval(&mut s, "square", "error: unbound symbol: square");
    eval(&mut s, "(require math)", "()");
    // The provided name is now bound, unqualified.
    eval(&mut s, "(square 9)", "81");
    // A private (non-provided) name stays invisible.
    eval(&mut s, "secret", "error: unbound symbol: secret");
    // Re-requiring the same module is idempotent, not a conflict.
    eval(&mut s, "(require math)", "()");
    eval(&mut s, "(square 3)", "9");
}

#[test]
fn test_interpreter_require_conflicting_imports_error() {
    let mut s = session();
    eval(&mut s, "(module a (provide dup) (define dup 1))", "()");
    eval(&mut s, "(module b (provide dup) (define dup 2))", "()");
    eval(&mut s, "(require a)", "()");
    eval(&mut s, "dup", "1");
    // b provides a name already imported from a: a conflict, not silent shadowing.
    eval(
        &mut s,
        "(require b)",
        "error: conflicting import: dup from a and b; rename one side, like (require (prefix-in b/ b)), or take only some names with only-in",
    );
    // The failed require left the existing import intact.
    eval(&mut s, "dup", "1");
}

/// Two modules that both provide `dup`, and `a` already required.
fn clashing_session() -> Interpreter {
    let mut s = session();
    eval(
        &mut s,
        "(module a (provide dup only-a) (define dup 1) (define only-a 10))",
        "()",
    );
    eval(
        &mut s,
        "(module b (provide zed dup) (define zed 9) (define dup 2))",
        "()",
    );
    eval(&mut s, "(require a)", "()");
    s
}

#[test]
fn test_interpreter_require_clash_binds_nothing() {
    let mut s = clashing_session();
    assert!(
        s.evaluate("(require b)")
            .unwrap()
            .starts_with("error: conflicting import: dup from a and b;")
    );
    // zed comes before dup in b's provides, and isn't left behind.
    eval(&mut s, "zed", "error: unbound symbol: zed");
}

#[test]
fn test_interpreter_require_prefix_in_resolves_a_clash() {
    let mut s = clashing_session();
    eval(&mut s, "(require (prefix-in b/ b))", "()");
    eval(&mut s, "(list dup b/dup b/zed)", "(1 2 9)");
    eval(&mut s, "zed", "error: unbound symbol: zed");
    // The same again is idempotent, and the prefix is any symbol.
    eval(&mut s, "(require (prefix-in b/ b))", "()");
    eval(&mut s, "(require (prefix-in b: b))", "()");
    eval(&mut s, "b:dup", "2");
    // (help "modules") says how.
    let help = s.evaluate("(help \"modules\")").unwrap();
    assert!(
        help.contains("prefix-in") && help.contains("only-in"),
        "{help}"
    );
    // Prefixed names can clash too, and say so.
    eval(&mut s, "(module c (provide b/dup) (define b/dup 3))", "()");
    eval(
        &mut s,
        "(require c)",
        "error: conflicting import: b/dup from b and c; rename one side, like (require (prefix-in c/ c)), or take only some names with only-in",
    );
}

#[test]
fn test_interpreter_require_only_in_resolves_a_clash() {
    let mut s = clashing_session();
    eval(&mut s, "(require (only-in b zed))", "()");
    eval(&mut s, "(list dup zed)", "(1 9)");
    // A name it doesn't provide is an error, and binds nothing.
    eval(
        &mut s,
        "(module c (provide x) (define x 1) (define y 2))",
        "()",
    );
    eval(
        &mut s,
        "(require (only-in c x y))",
        "error: only-in: module c does not provide y",
    );
    eval(&mut s, "x", "error: unbound symbol: x");
}

#[test]
fn test_interpreter_require_import_sets_nest() {
    let mut s = clashing_session();
    eval(&mut s, "(require (prefix-in b/ (only-in b dup)))", "()");
    eval(&mut s, "b/dup", "2");
    eval(&mut s, "b/zed", "error: unbound symbol: b/zed");
    // only-in outside names what the prefix made
    eval(&mut s, "(require (only-in (prefix-in q/ b) q/zed))", "()");
    eval(&mut s, "q/zed", "9");
    eval(
        &mut s,
        "(require (only-in (prefix-in q/ b) zed))",
        "error: only-in: module b does not provide zed",
    );
    // A module can provide what it imported under a prefix.
    eval(
        &mut s,
        "(module r (require (prefix-in b/ b)) (provide b/dup))",
        "()",
    );
    eval(&mut s, "(require (prefix-in r/ r))", "()");
    eval(&mut s, "r/b/dup", "2");
}

#[test]
fn test_interpreter_require_prefix_in_functions_records_and_contracts() {
    let mut s = session();
    eval(
        &mut s,
        "(module g (provide point point.x (contract-out (inc (-> s32 s32)))) (record point (x s32) (y s32)) (define k 1) (define inc (lambda (n) (+ n k))))",
        "()",
    );
    eval(&mut s, "(require (prefix-in g/ g))", "()");
    // The function still runs in its own module, and blame names it as provided.
    eval(&mut s, "(g/inc 1)", "2");
    eval(
        &mut s,
        "(g/inc \"a\")",
        "error: inc: main passed string where s32 was promised (argument 1)",
    );
    // A record's constructor and accessors are values, so they take the prefix. Its name in
    // a match pattern or a type is not, so it doesn't.
    eval(&mut s, "(g/point.x (g/point 3 4))", "3");
    eval(&mut s, "(match (g/point 3 4) ((point a b) (+ a b)))", "7");
    eval(&mut s, "(point 3 4)", "error: unbound symbol: point");
}

#[test]
fn test_interpreter_require_refuses_malformed_import_sets() {
    let mut s = clashing_session();
    let sets =
        "require expects a module name, (only-in MODULE name ...) or (prefix-in PREFIX MODULE)";
    for (source, error) in [
        ("(require 5)", sets),
        ("(require (rename-in b (dup d)))", sets),
        ("(require (prefix-in b/ (list b)))", sets),
        (
            "(require (only-in))",
            "only-in expects (only-in MODULE name ...)",
        ),
        (
            "(require (only-in b 5))",
            "only-in expects symbols after the module",
        ),
        (
            "(require (prefix-in b/))",
            "prefix-in expects (prefix-in PREFIX MODULE)",
        ),
        (
            "(require (prefix-in \"b/\" b))",
            "prefix-in expects a symbol prefix",
        ),
        (
            "(require (prefix-in m/ main))",
            "module cannot require itself: main",
        ),
    ] {
        eval(&mut s, source, &format!("error: {error}"));
    }
}

#[test]
fn test_interpreter_require_edge_cases() {
    let mut s = session();
    // Providing a name the module never defines is caught at require time.
    eval(&mut s, "(module c (provide missing))", "()");
    eval(
        &mut s,
        "(require c)",
        "error: module c provides undefined name missing",
    );
    // A module cannot require itself (main is the implicit top-level module).
    eval(
        &mut s,
        "(require main)",
        "error: module cannot require itself: main",
    );
    // require is top-level only.
    eval(
        &mut s,
        "((lambda () (require c)))",
        "error: require is only supported at top level (in a lambda, module main)",
    );
    // Without an explicit source, an unloaded module does not resolve by name.
    eval(
        &mut s,
        "(require nope)",
        "error: module is not loaded; give its source like (require name \"path\"): nope",
    );
    // A non-string source is rejected before any load is attempted.
    eval(
        &mut s,
        "(require nope 5)",
        "error: require source must be a string path",
    );
}

#[test]
fn test_interpreter_match_destructures_records() {
    let mut s = session();
    // A record can be destructured positionally in match, like a one-case variant (F3).
    eval(
        &mut s,
        "(record point (x s32) (y s32)) (define p (point 3 4)) (match p ((point a b) (+ a b)))",
        "7",
    );
    // The fall-through error now names records as a matchable shape, too.
    eval(
        &mut s,
        "(match 5 ((point a b) a))",
        "error: match expects an option, result, variant, or record",
    );
}

#[test]
fn test_interpreter_help_tcp_event_shape() {
    // (help "tcp") must describe on-data/on-close as 2-element lists, not the
    // misleading "(sequence conn-id bytes)" that reads as a 3-element list (F8).
    let mut s = session();
    let out = s.evaluate("(help \"tcp\")").unwrap();
    assert!(out.contains("(conn-id bytes)"), "{out}");
    assert!(!out.contains("(sequence conn-id bytes)"), "{out}");
}

#[test]
fn test_interpreter_module_function_closes_over_home_module() {
    let mut s = session();
    // A module's provided function uses a PRIVATE helper. When required and called
    // from another module (main), the function must still see its home module's env.
    eval(
        &mut s,
        "(module a (provide f) (define helper (lambda (x) (* x 2))) (define f (lambda (x) (helper x))))",
        "()",
    );
    eval(&mut s, "(require a)", "()");
    // f runs in main, but (helper x) must resolve in a — not in main.
    eval(&mut s, "(f 21)", "42");
    // The private helper itself stays invisible in main.
    eval(&mut s, "helper", "error: unbound symbol: helper");
}

#[test]
fn test_interpreter_cross_module_call_chain_restores_scope() {
    let mut s = session();
    // base.g uses a private helper bh. mid.f calls base.g (imported). Calling f from
    // main must switch main->mid->base and unwind correctly, each level seeing its
    // own module's env.
    eval(
        &mut s,
        "(module base (provide g) (define bh (lambda (x) (+ x 100))) (define g (lambda (x) (bh x))))",
        "()",
    );
    eval(
        &mut s,
        "(module mid (require base) (provide f) (define f (lambda (x) (g x))))",
        "()",
    );
    eval(&mut s, "(require mid)", "()");
    eval(&mut s, "(f 5)", "105");
    // Neither base's private helper nor base.g leaked into main (mid only provided f).
    eval(&mut s, "bh", "error: unbound symbol: bh");
    eval(&mut s, "g", "error: unbound symbol: g");
    // And main still works normally afterward (scope restored).
    eval(&mut s, "(define x 7)", "7");
    eval(&mut s, "(f x)", "107");
}

#[test]
fn test_interpreter_tail_recursion_is_not_depth_limited() {
    let mut s = session();
    // A tail-recursive loop. Each iteration is in tail position, so it must not
    // grow the eval nesting depth — deep loops should run, not hit the limit.
    eval(
        &mut s,
        "(define count (lambda (i n) (if (< i n) (count (+ i 1) n) i)))",
        "#<closure>",
    );
    eval(&mut s, "(count 0 50)", "50");
    eval(&mut s, "(count 0 500)", "500");
    eval(&mut s, "(count 0 5000)", "5000");
}

#[test]
fn test_interpreter_reload_edge_cases() {
    let mut s = session();
    // Reloading a module that was never loaded is an error.
    eval(&mut s, "(reload nope)", "error: module is not loaded: nope");
    // A module defined in-session has no source to re-read.
    eval(&mut s, "(module m (provide x) (define x 1))", "()");
    eval(
        &mut s,
        "(reload m)",
        "error: module has no source to reload (it was defined in-session): m",
    );
    eval(
        &mut s,
        "(reload main)",
        "error: module cannot reload itself: main",
    );
    eval(
        &mut s,
        "(reload 5)",
        "error: reload expects a symbol module name",
    );
    eval(&mut s, "(reload)", "error: reload expects (reload name)");
    eval(
        &mut s,
        "((lambda () (reload m)))",
        "error: reload is only supported at top level (in a lambda, module main)",
    );
}

#[test]
fn test_interpreter_modules_lists_what_is_loaded() {
    let mut s = session();
    eval(&mut s, "(modules)", "()");
    eval(
        &mut s,
        "(module m (provide ask) (define ask (lambda () (modules))))",
        "()",
    );
    eval(&mut s, "(modules)", r#"(("m" ""))"#);
    // the same asked from inside a module, which is then the current one
    eval(&mut s, "(require m)", "()");
    eval(&mut s, "(ask)", r#"(("m" ""))"#);
    eval(&mut s, "(modules 1)", "error: modules expects no arguments");
}

#[test]
fn test_interpreter_help_documents_reload() {
    let mut s = session();
    let out = s.evaluate("(help)").unwrap();
    assert!(out.contains("(reload NAME)"), "{out}");
    let out = s.evaluate("(help \"modules\")").unwrap();
    assert!(out.contains("(reload greet)"), "{out}");
}

/// One count from `(memory-stats)`, which prints as `(("name" n) ...)`.
fn stat(session: &mut Interpreter, name: &str) -> i64 {
    let out = session.evaluate("(memory-stats)").unwrap();
    let key = format!("(\"{name}\" ");
    let start = out
        .find(&key)
        .unwrap_or_else(|| panic!("no {name} in {out}"))
        + key.len();
    let digits: String = out[start..]
        .chars()
        .take_while(|c| c.is_ascii_digit())
        .collect();
    digits.parse().unwrap_or_else(|_| panic!("{name} in {out}"))
}

#[test]
fn test_interpreter_redefinition_replaces_bindings() {
    let mut s = session();
    eval(&mut s, "(define x 0)", "0");
    eval(&mut s, "(define f (lambda (y) y))", "#<closure>");
    let bindings = stat(&mut s, "bindings");
    // 1,000 redefinitions, 250 to an input (the input limit is 4 KB).
    for chunk in 0..4 {
        let source: Vec<String> = (0..250)
            .map(|i| format!("(define x {})", chunk * 250 + i))
            .collect();
        s.evaluate(&source.join(" ")).unwrap();
    }
    for _ in 0..10 {
        eval(&mut s, "(define f (lambda (y) (+ y x)))", "#<closure>");
    }
    assert_eq!(stat(&mut s, "bindings"), bindings);
    eval(&mut s, "x", "999");
    eval(&mut s, "(f 1)", "1000");
    // A new name still adds a binding.
    eval(&mut s, "(define z 1)", "1");
    assert_eq!(stat(&mut s, "bindings"), bindings + 1);
}

#[test]
fn test_interpreter_macro_redefinition_replaces_macro() {
    let mut s = session();
    eval(&mut s, "(defmacro twice (e) `(+ ,e ,e))", "()");
    let macros = stat(&mut s, "macros");
    for _ in 0..20 {
        eval(&mut s, "(defmacro twice (e) `(* 2 ,e))", "()");
    }
    eval(
        &mut s,
        "(define-syntax twice (syntax-rules () ((_ e) (* 3 e))))",
        "()",
    );
    assert_eq!(stat(&mut s, "macros"), macros);
    eval(&mut s, "(twice 5)", "15");
}

#[test]
fn test_interpreter_repeated_provide_still_binds_once() {
    let mut s = session();
    eval(
        &mut s,
        "(module m (provide a) (provide a b) (define a 1) (define b 2))",
        "()",
    );
    eval(&mut s, "(require m)", "()");
    eval(&mut s, "(+ a b)", "3");
}

#[test]
fn test_interpreter_memory_stats() {
    let mut s = session();
    let out = s.evaluate("(memory-stats)").unwrap();
    for name in [
        "heap-bytes",
        "heap-pages",
        "bindings",
        "modules",
        "types",
        "macros",
        "events",
        "events-dropped",
        "handles",
    ] {
        assert!(out.contains(&format!("(\"{name}\" ")), "{name} in {out}");
    }
    assert_eq!(stat(&mut s, "events"), 0);
    assert_eq!(stat(&mut s, "events-dropped"), 0);
    assert_eq!(stat(&mut s, "handles"), 0);
    let heap = stat(&mut s, "heap-bytes");
    let types = stat(&mut s, "types");
    eval(&mut s, "(record point (x s32) (y s32))", "()");
    assert_eq!(stat(&mut s, "types"), types + 1);
    assert!(stat(&mut s, "heap-bytes") > heap);
    eval(
        &mut s,
        "(memory-stats 1)",
        "error: memory-stats expects no arguments",
    );
    let out = s.evaluate("(help)").unwrap();
    assert!(
        out.contains("(memory-stats)") && out.contains("(handles)"),
        "{out}"
    );
    assert!(out.contains("(event-buffer N)"), "{out}");
}

#[test]
fn test_interpreter_event_buffer_returns_old_limit() {
    let mut s = session();
    eval(&mut s, "(event-buffer 10)", "256");
    eval(&mut s, "(event-buffer 0)", "10");
    eval(&mut s, "(event-buffer 256)", "0");
    eval(
        &mut s,
        "(event-buffer -1)",
        "error: event-buffer expects a limit of 0 or more",
    );
    eval(&mut s, "(handles)", "()");
}

#[test]
fn test_interpreter_ordering_comparisons() {
    let mut s = session();
    for (source, expected) in [
        ("(< 1 2)", "1"),
        ("(> 1 2)", "0"),
        ("(> 2 1)", "1"),
        ("(<= 2 2)", "1"),
        ("(<= 3 2)", "0"),
        ("(>= 2 2)", "1"),
        ("(>= 1 2)", "0"),
        ("(> -1 -2)", "1"),
        ("(> 5s64 4s64)", "1"),
        ("(<= 5s64 4s64)", "0"),
        ("(>= -5s64 -5s64)", "1"),
        ("(> 2.5 1.5)", "1"),
        ("(<= 1.5 1.5)", "1"),
        ("(>= 1.0 2.0)", "0"),
        ("(> 2.5f32 1.5f32)", "1"),
        ("(<= 2.5f32 1.5f32)", "0"),
        ("(>= 1.5f32 1.5f32)", "1"),
        (
            "(> 1 2.0)",
            "error: expected matching integer types, got s32 and f64; give a literal the type, like 1000u64, or cast with (s64 x)",
        ),
        ("(>= 1)", "error: expected two arguments"),
        ("(define gt >)", "#<builtin >>"),
        ("(gt 3 2)", "1"),
    ] {
        eval(&mut s, source, expected);
    }
}

#[test]
fn test_interpreter_string_append_is_variadic() {
    let mut s = session();
    eval(&mut s, "(string-append)", "\"\"");
    eval(&mut s, "(string-append \"a\")", "\"a\"");
    eval(&mut s, "(string-append \"a\" \"b\")", "\"ab\"");
    eval(
        &mut s,
        "(string-append \"a\" \"b\" \"c\" \"d\")",
        "\"abcd\"",
    );
    eval(
        &mut s,
        "(string-append \"a\" 1 \"c\")",
        "error: string-append expects string arguments",
    );
    eval(&mut s, "(string=? \"a\" \"a\")", "1");
}

#[test]
fn test_interpreter_lambda_and_let_bodies_are_implicit_begin() {
    let mut s = session();
    eval(
        &mut s,
        "(define f (lambda (x) (+ x 1) (+ x 2)))",
        "#<closure>",
    );
    eval(&mut s, "(f 40)", "42");
    // Earlier forms run, and a failure in one stops the body.
    eval(
        &mut s,
        "(define g (lambda (x) (error \"stop\") x))",
        "#<closure>",
    );
    eval(&mut s, "(g 1)", "error: stop (in g, module main)");
    eval(&mut s, "(let (x 1) (+ x 1) (+ x 41))", "42");
    eval(&mut s, "(let (x : s64 1) x (i64.add x 41s64))", "42s64");
    // The last form stays in tail position: a long loop in a multi-form body.
    eval(
        &mut s,
        "(define loop (lambda (n) n (if (= n 0) 0 (loop (- n 1)))))",
        "#<closure>",
    );
    eval(&mut s, "(loop 10000)", "0");
    eval(
        &mut s,
        "(define count (lambda (n) (let (m (- n 1)) m (if (< m 0) 0 (count m)))))",
        "#<closure>",
    );
    eval(&mut s, "(count 10000)", "0");
    eval(
        &mut s,
        "(lambda (x))",
        "error: lambda expects parameters and a body",
    );
    eval(
        &mut s,
        "(let (x 1))",
        "error: let expects a binding and a body",
    );
}

#[test]
fn test_interpreter_define_function_shorthand() {
    let mut s = session();
    eval(&mut s, "(define (sq x) (* x x))", "#<closure>");
    eval(&mut s, "(sq 7)", "49");
    eval(&mut s, "(define (seven) 7)", "#<closure>");
    eval(&mut s, "(seven)", "7");
    // The body is an implicit begin, and the function can call itself.
    eval(
        &mut s,
        "(define (count n) n (if (= n 0) 0 (count (- n 1))))",
        "#<closure>",
    );
    eval(&mut s, "(count 10000)", "0");
    eval(&mut s, "(define (f x x) x)", "error: duplicate parameter");
    eval(
        &mut s,
        "(define (f x))",
        "error: define expects a body after (name param ...)",
    );
    eval(
        &mut s,
        "(define ((f x) y) y)",
        "error: define expects (define (name param ...) body ...)",
    );
    eval(&mut s, "(define () 1)", "error: define expects a symbol");
    eval(
        &mut s,
        "(define-syntax def (syntax-rules () ((_ n v) (define (n) v)))) (def eight 8) (eight)",
        "8",
    );
    // A module's error still names the definition.
    eval(
        &mut s,
        "(module m (define (go x x) x))",
        "error: in (define (go x x) ...): duplicate parameter",
    );
}

#[test]
fn test_interpreter_let_binds_several_names() {
    let mut s = session();
    eval(&mut s, "(let ((x 1) (y 2)) (+ x y))", "3");
    eval(&mut s, "(let ((x 41)) x (+ x 1))", "42");
    eval(&mut s, "(let () 5)", "5");
    eval(&mut s, "(let ((x : s64 1) (y 2)) (list x y))", "(1s64 2)");
    // As in Scheme, no binding sees another.
    eval(&mut s, "(define x 10)", "10");
    eval(&mut s, "(let ((x 1) (y x)) y)", "10");
    eval(&mut s, "(let ((a 1) (b a)) b)", "error: unbound symbol: a");
    eval(
        &mut s,
        "(let ((a 1) (a 2)) a)",
        "error: duplicate let binding",
    );
    eval(
        &mut s,
        "(let ((a 1) b) a)",
        "error: invalid let binding or unsupported type",
    );
    eval(&mut s, "(let ((5 1)) 2)", "error: let expects a symbol");
    eval(
        &mut s,
        "(let go ((n 3)) (go n))",
        "error: let expects (name value) or ((name value) ...); there is no named let, so define a function that calls itself",
    );
    // Closures capture the names, and the body's last form is a tail call.
    eval(
        &mut s,
        "((let ((a 1) (b 2)) (lambda (c) (+ a (+ b c)))) 3)",
        "6",
    );
    eval(
        &mut s,
        "(define loop (lambda (n) (let ((m (- n 1)) (z 0)) (if (< m z) z (loop m)))))",
        "#<closure>",
    );
    eval(&mut s, "(loop 10000)", "0");
    // Hygienic macros keep their names apart, and generics fill in type variables.
    eval(
        &mut s,
        "(define-syntax with-temp (syntax-rules () ((_ body) (let ((tmp 0) (u 1)) body)))) (let ((tmp 42)) (with-temp tmp))",
        "42",
    );
    eval(
        &mut s,
        "(fn twice ((x T)) (list T) (where T) (let ((a : T x) (e (list-new T))) (list-push (list-push e a) a))) (twice 3)",
        "#<list s32 (3 3)>",
    );
}

#[test]
fn test_interpreter_unsigned_arithmetic_and_casts() {
    let mut s = session();
    for (source, expected) in [
        ("(- 10u64 3u64)", "7u64"),
        ("(+ 10u64 3u64)", "13u64"),
        ("(/ 5000u64 1000u64)", "5u64"),
        ("(* 3u64 4u64)", "12u64"),
        ("(- 0u64 1u64)", "18446744073709551615u64"),
        ("(> (- 0u64 1u64) 1u64)", "1"),
        ("(< 2u64 3u64)", "1"),
        ("(= 2u64 2u64)", "1"),
        ("(/ 1u64 0u64)", "error: division by zero"),
        (
            "(/ 5000u64 1000)",
            "error: expected matching integer types, got u64 and s32; give a literal the type, like 1000u64, or cast with (s64 x)",
        ),
        ("(s64 7u64)", "7s64"),
        ("(s32 7u64)", "7"),
        ("(f64 (- 0u64 1u64))", "1.8446744073709552e19f64"),
        ("(s64 (- 0u64 1u64))", "-1s64"),
        (
            "(+ 1u64 2s64)",
            "error: expected matching integer types, got u64 and s64; give a literal the type, like 1000u64, or cast with (s64 x)",
        ),
        (
            "(- 1 2u64)",
            "error: expected matching integer types, got s32 and u64; give a literal the type, like 1000u64, or cast with (s64 x)",
        ),
        ("(let (x : u64 5) x)", "5u64"),
    ] {
        eval(&mut s, source, expected);
    }
}

#[test]
fn test_interpreter_byte_arithmetic_and_casts() {
    let mut s = session();
    eval(&mut s, "(define a (car (string->bytes \"a\")))", "#<u8 97>");
    for (source, expected) in [
        // out of a byte
        ("(s32 a)", "97"),
        ("(s64 a)", "97s64"),
        ("(f32 a)", "97f32"),
        ("(f64 a)", "97f64"),
        ("(s32 (car (string->bytes \"\\xFF\")))", "255"),
        ("(+ (s32 a) 1)", "98"),
        // bytes with bytes: unsigned, wrapping at 8 bits
        ("(+ a (u8 1))", "#<u8 98>"),
        ("(+ (u8 200) (u8 100))", "#<u8 44>"),
        ("(- (u8 0) (u8 1))", "#<u8 255>"),
        ("(* (u8 16) (u8 17))", "#<u8 16>"),
        ("(/ (u8 200) (u8 3))", "#<u8 66>"),
        ("(/ a (u8 0))", "error: division by zero"),
        ("(+ (u8 1) (u8 2) (u8 3))", "#<u8 6>"),
        ("(= a (u8 97))", "1"),
        ("(< a (u8 200))", "1"),
        ("(> a (u8 200))", "0"),
        ("(<= a a)", "1"),
        ("(>= (u8 1) a)", "0"),
        // a byte with another type says how to convert it
        (
            "(+ a 1)",
            "error: expected matching integer types, got u8 and s32; cast the byte with (s32 x)",
        ),
        (
            "(= 97 a)",
            "error: expected matching integer types, got s32 and u8; cast the byte with (s32 x)",
        ),
        (
            "(+ 1u64 a)",
            "error: expected matching integer types, got u64 and u8; cast the byte with (u64 x)",
        ),
        (
            "(+ a \"x\")",
            "error: expected matching integer types, got u8 and string; cast the byte with (s32 x)",
        ),
        ("(s32 \"a\")", "error: expected numeric argument"),
        ("(+ \"a\" 1)", "error: expected integer arguments"),
    ] {
        eval(&mut s, source, expected);
    }
}

#[test]
fn test_interpreter_unsigned_casts() {
    let mut s = session();
    eval(&mut s, "(define a (car (string->bytes \"a\")))", "#<u8 97>");
    eval(&mut s, "(define big 5000000000s64)", "5000000000s64");
    eval(&mut s, "(define minus -1)", "-1");
    eval(
        &mut s,
        "(fn same ((x T)) T (where T) x)",
        "#<generic-function>",
    );
    for (source, expected) in [
        ("(u64 5)", "5u64"),
        ("(u32 5)", "5u32"),
        ("(u16 5)", "5u16"),
        ("(u8 5)", "#<u8 5>"),
        ("(u64 a)", "97u64"),
        ("(u32 a)", "97u32"),
        ("(u16 a)", "97u16"),
        // integers keep their low bits, as (s32 x) does
        ("(u64 minus)", "18446744073709551615u64"),
        ("(u32 minus)", "4294967295u32"),
        ("(u16 minus)", "65535u16"),
        ("(u8 minus)", "#<u8 255>"),
        ("(u64 big)", "5000000000u64"),
        ("(u32 big)", "705032704u32"),
        ("(u16 big)", "61952u16"),
        ("(u8 (u16 257))", "#<u8 1>"),
        ("(u16 (u32 65537))", "1u16"),
        ("(u32 (u64 minus))", "4294967295u32"),
        ("(u64 (u32 minus))", "4294967295u64"),
        // and back
        ("(s32 (u32 minus))", "-1"),
        ("(s64 (u32 minus))", "4294967295s64"),
        ("(s32 (u16 minus))", "65535"),
        ("(f64 (u32 minus))", "4294967295f64"),
        // a literal must fit
        ("(u64 5000000000)", "5000000000u64"),
        ("(u64 -1)", "error: integer out of u64 range"),
        ("(u32 4294967296)", "error: integer out of u32 range"),
        ("(u16 65536)", "error: integer out of u16 range"),
        ("(u8 256)", "error: integer out of u8 range"),
        // floats truncate toward zero and must fit
        ("(u8 255.9)", "#<u8 255>"),
        ("(u8 -0.5)", "#<u8 0>"),
        ("(u16 2.5f32)", "2u16"),
        ("(u32 4294967295.0)", "4294967295u32"),
        ("(u64 1.0e19)", "10000000000000000000u64"),
        (
            "(u8 256.0)",
            "error: float-to-integer conversion out of range",
        ),
        (
            "(u16 65536.0)",
            "error: float-to-integer conversion out of range",
        ),
        (
            "(u32 -1.0)",
            "error: float-to-integer conversion out of range",
        ),
        (
            "(u64 nanf64)",
            "error: float-to-integer conversion out of range",
        ),
        ("(5 : u64)", "5u64"),
        ("(a : u32)", "97u32"),
        ("(+ (u32 minus) (u32 1))", "0u32"),
        ("(+ (u16 2) (u16 3))", "5u16"),
        ("(same (u64 5))", "5u64"),
        ("u64", "#<builtin u64>"),
        ("(u64)", "error: wrong number of arguments"),
        ("(u64 \"5\")", "error: expected numeric argument"),
        // the names are only defaults
        ("(let (u8 3) u8)", "3"),
    ] {
        eval(&mut s, source, expected);
    }
}

#[test]
fn test_inferred_results_cross_a_module_boundary() {
    let mut s = session();
    eval(
        &mut s,
        "(module results (provide check) (define check (lambda (n) (if n (ok n) (err \"zero\")))))",
        "()",
    );
    eval(&mut s, "(require results)", "()");
    eval(&mut s, "(check 1)", "(ok 1)");
    eval(&mut s, "(check 0)", "(err \"zero\")");
    eval(&mut s, "(match (check 1) ((ok v) v) ((err e) e))", "1");
    eval(
        &mut s,
        "(match (check 0) ((ok v) v) ((err e) e))",
        "\"zero\"",
    );
}

#[test]
fn test_interpreter_string_index() {
    let mut s = session();
    for (source, expected) in [
        (r#"(string-index "hello" 108)"#, "2"),
        (r#"(string-index "hello" 108 3)"#, "3"),
        (r#"(string-index "hello" 108 4)"#, "-1"),
        (r#"(string-index "hello" 122)"#, "-1"),
        (r#"(string-index "hello" 300)"#, "-1"),
        (r#"(string-index "a\xFFb" 255)"#, "1"),
        (r#"(string-index "a\0b" 0)"#, "1"),
        (r#"(string-index "hello" (car (string->bytes "o")))"#, "4"),
        (r#"(string-index "hello" "l")"#, "2"),
        (r#"(string-index "hello" "lo")"#, "3"),
        (r#"(string-index "hello" "hello")"#, "0"),
        (r#"(string-index "hello" "hello!")"#, "-1"),
        (r#"(string-index "abab" "ab" 1)"#, "2"),
        (r#"(string-index "abab" "ab" 3)"#, "-1"),
        (r#"(string-index "aaab" "aab")"#, "1"),
        (r#"(string-index "abcabcabd" "abcabd")"#, "3"),
        (r#"(string-index "abacabab" "abab")"#, "4"),
        (r#"(string-index "hello" "xyz")"#, "-1"),
        // A position past the end finds nothing; the end itself holds only "".
        (r#"(string-index "hello" 108 6)"#, "-1"),
        (r#"(string-index "hello" "lo" 99)"#, "-1"),
        (r#"(string-index "hello" "" 2)"#, "2"),
        (r#"(string-index "hello" "" 5)"#, "5"),
        (r#"(string-index "hello" "" 6)"#, "-1"),
        (r#"(string-index "" 97)"#, "-1"),
        (
            r#"(string-index "hello" 108 -1)"#,
            "error: string-index expects a start of 0 or more",
        ),
        (
            r#"(string-index "hello" 'x)"#,
            "error: string-index expects a byte or a string to find",
        ),
        (
            r#"(string-index 5 108)"#,
            "error: string-index expects a string to search",
        ),
        (
            r#"(string-index "hello")"#,
            "error: string-index expects (string-index s byte-or-string [from])",
        ),
    ] {
        eval(&mut s, source, expected);
    }
}

#[test]
fn test_interpreter_utf8_number_and_hex_helpers() {
    let mut s = session();
    for (source, expected) in [
        // "aé€😀b": code points of 1, 2, 3, 4 and 1 bytes.
        (r#"(define t "aé€😀b")"#, r#""aé€😀b""#),
        (r#"(string-len t)"#, "11"),
        (r#"(utf8-length t)"#, "5"),
        (r#"(utf8-length "")"#, "0"),
        (r#"(utf8-length "abc")"#, "3"),
        (r#"(utf8-offset t 0)"#, "0"),
        (r#"(utf8-offset t 2)"#, "3"),
        (r#"(utf8-offset t 4)"#, "10"),
        (r#"(utf8-offset t 5)"#, "11"),
        (r#"(utf8-offset "" 0)"#, "0"),
        (r#"(utf8-substring t 1 3)"#, r#""é€""#),
        (r#"(utf8-substring t 3 4)"#, r#""😀""#),
        (r#"(utf8-substring t 0 5)"#, r#""aé€😀b""#),
        (r#"(utf8-substring t 5 5)"#, r#""""#),
        (r#"(utf8-substring t 2 2)"#, r#""""#),
        // Ill-formed bytes count, never fail: a stray continuation byte joins the
        // code point before it, and a leading one is part of code point 0.
        (r#"(utf8-length "a\x80b")"#, "2"),
        (r#"(utf8-length "\x80\x80")"#, "1"),
        (r#"(utf8-offset "a\x80b" 1)"#, "2"),
        (
            r#"(utf8-offset t 6)"#,
            "error: utf8-offset index out of range",
        ),
        (
            r#"(utf8-offset t -1)"#,
            "error: utf8-offset index out of range",
        ),
        (
            r#"(utf8-substring t 3 2)"#,
            "error: utf8-substring bounds out of range",
        ),
        (
            r#"(utf8-substring t 4 6)"#,
            "error: utf8-substring bounds out of range",
        ),
        (
            r#"(utf8-substring t 1)"#,
            "error: utf8-substring expects (utf8-substring s from to)",
        ),
        (r#"(utf8-length 5)"#, "error: utf8-length expects a string"),
        // string->s32 takes an optional "-" and digits, nothing else.
        (r#"(string->s32 "0")"#, "(some 0)"),
        (r#"(string->s32 "42")"#, "(some 42)"),
        (r#"(string->s32 "007")"#, "(some 7)"),
        (r#"(string->s32 "-17")"#, "(some -17)"),
        (r#"(string->s32 "2147483647")"#, "(some 2147483647)"),
        (r#"(string->s32 "-2147483648")"#, "(some -2147483648)"),
        (r#"(string->s32 "2147483648")"#, "(none)"),
        (r#"(string->s32 "-2147483649")"#, "(none)"),
        (r#"(string->s32 "99999999999")"#, "(none)"),
        (r#"(string->s32 "")"#, "(none)"),
        (r#"(string->s32 "-")"#, "(none)"),
        (r#"(string->s32 "+1")"#, "(none)"),
        (r#"(string->s32 " 1")"#, "(none)"),
        (r#"(string->s32 "1a")"#, "(none)"),
        (r#"(string->s32 "1-")"#, "(none)"),
        (r#"(string->s32 "１")"#, "(none)"),
        (
            r#"(match (string->s32 "12") ((some n) (+ n 1)) ((none) -1))"#,
            "13",
        ),
        // hex? wants lowercase hex digits, at least one.
        (r#"(hex? "0123456789abcdef")"#, "1"),
        (r#"(hex? "")"#, "0"),
        (r#"(hex? "ABC")"#, "0"),
        (r#"(hex? "abg")"#, "0"),
        (r#"(hex? "ab:")"#, "0"),
        (r#"(hex? "a/")"#, "0"),
        (r#"(hex? "a`")"#, "0"),
        (r#"(hex? 'x)"#, "error: hex? expects a string"),
    ] {
        eval(&mut s, source, expected);
    }
}

/// The smallest step limit SOURCE succeeds under.
/// A limit below the 1000 floor can't be set, so callers pad SOURCE past it.
fn steps_needed(s: &mut Interpreter, source: &str) -> i32 {
    let (mut low, mut high) = (1000, 20_000_000);
    while low < high {
        let limit = (low + high) / 2;
        s.evaluate(&format!("(step-limit {limit})")).unwrap();
        if s.evaluate(source)
            .unwrap()
            .starts_with("error: evaluation step limit")
        {
            low = limit + 1;
        } else {
            high = limit;
        }
    }
    s.evaluate("(step-limit 20000000)").unwrap();
    low
}

/// A native scan costs the same few steps at any length; an interpreted one costs
/// steps per byte.
#[test]
fn test_interpreter_string_index_step_cost() {
    let mut s = session();
    eval(
        &mut s,
        "(define grow (lambda (t n) (if (= n 0) t (grow (string-append t t) (- n 1)))))
         (define scan (lambda (t b i)
           (if (= i (string-len t)) -1
             (if (= (string-ref t i) b) i (scan t b (+ i 1))))))
         (define spin (lambda (n) (if (= n 0) 0 (spin (- n 1)))))
         0",
        "0",
    );
    eval(&mut s, "(define long (grow \"a\" 16)) 0", "0");
    eval(&mut s, "(define needle (grow \"a\" 15)) 0", "0");

    let padding = steps_needed(&mut s, "(spin 1000)");
    let native = |s: &mut Interpreter, call: &str| {
        steps_needed(s, &format!("(begin (spin 1000) {call})")) - padding
    };
    let byte = native(&mut s, "(string-index long 98)");
    let string = native(&mut s, "(string-index long \"ab\")");
    assert_eq!(byte, native(&mut s, "(string-index \"a\" 98)"));
    let interpreted = steps_needed(&mut s, "(scan long 98 0)");
    println!(
        "65536-byte scan: native byte {byte}, native string {string}, interpreted {interpreted}"
    );
    assert!(byte < 10, "{byte}");
    assert!(string < 10, "{string}");
    assert!(interpreted > 65536 * 10, "{interpreted}");

    // Input that a plain scan would take 2^31 comparisons over stays linear.
    eval(
        &mut s,
        "(string-index long (string-append needle \"b\"))",
        "-1",
    );
}

/// A `)` missing from one define in a module leaves the module open, so the error names
/// the define that swallowed the next one too (t-e4fb4e).
#[test]
fn test_interpreter_unclosed_module_names_the_define() {
    let mut s = session();
    let unclosed = "unclosed parenthesis: the one that opens here is never closed";
    for (source, expected) in [
        (
            "(module m\n  (provide a)\n  (define a (+ 1 2)\n  (define b 3)\n  (define c 4))",
            "error: line 1, column 1: UNCLOSED; define b (line 4, column 3) is inside define a (line 3, column 3), so a ')' is missing between them",
        ),
        // Not the first define, and (define (name param ...) body) has its name too.
        (
            "(module m\n  (define a 1)\n  (define (f x)\n    (if x (car x) 2)\n  (define (g x) x))",
            "error: line 1, column 1: UNCLOSED; define g (line 5, column 3) is inside define f (line 3, column 3), so a ')' is missing between them",
        ),
        // Any form that holds a define is the open one.
        (
            "(module m\n  (provide a\n  (define a 1))",
            "error: line 1, column 1: UNCLOSED; define a (line 3, column 3) is inside provide a (line 2, column 3), so a ')' is missing between them",
        ),
        // Parentheses in strings and comments don't count; defines in data and in macros'
        // templates are where they belong.
        (
            "(module m\n  (define s \"(define \\\" (\") ; (define (\n  (define q '(define x 1))\n  (define-syntax d (syntax-rules () ((_ n) (define n 1))))\n  (define a (list 1 2)\n  (define b 3))",
            "error: line 1, column 1: UNCLOSED; define b (line 6, column 3) is inside define a (line 5, column 3), so a ')' is missing between them",
        ),
        (
            "(module m\n  (define s ##\"(define \"# (\\\"##)\n  (define a (list 1 2)\n  (define b 3))",
            "error: line 1, column 1: UNCLOSED; define b (line 4, column 3) is inside define a (line 3, column 3), so a ')' is missing between them",
        ),
        // Only the module's own ')' is missing: there is nothing more to say.
        (
            "(module m\n  (define a 1)\n  (define b #'x)",
            "error: line 1, column 1: UNCLOSED",
        ),
        // The error already points at the define.
        (
            "(define a (+ 1 2)\n(define b 3)",
            "error: line 1, column 1: UNCLOSED",
        ),
    ] {
        eval(&mut s, source, &expected.replace("UNCLOSED", unclosed));
    }
}

/// `(error-text e)` is any error as text, so one helper can add to a string (what `call`
/// gives) and to a variant (what the runtime and filesystem verbs give): t-b9d779.
#[test]
fn test_interpreter_error_text() {
    let mut s = session();
    s.evaluate("(variant why (gone) (refused string) (both string s32))")
        .unwrap();
    s.evaluate("(variant outer (failed why))").unwrap();
    eval(
        &mut s,
        r#"(define need (lambda (doing r)
             (match r ((ok v) v) ((err e) (error (string-append doing ": " (error-text e)))))))"#,
        "#<closure>",
    );
    for (source, expected) in [
        (r#"(error-text "plain")"#, r#""plain""#),
        (r#"(error-text (gone))"#, r#""gone""#),
        (r#"(error-text (refused "no"))"#, r#""refused: no""#),
        (
            r#"(error-text (failed (refused "no")))"#,
            r#""failed: refused: no""#,
        ),
        (r#"(error-text (failed (gone)))"#, r#""failed: gone""#),
        // Anything else is as it prints.
        (r#"(error-text (both "a" 2))"#, r#""(both \"a\" 2)""#),
        (r#"(error-text 42)"#, r#""42""#),
        (r#"(need "adding" (ok 3))"#, "3"),
        (
            r#"(need "adding" (err "no"))"#,
            "error: adding: no (in need, module main)",
        ),
        (
            r#"(need "adding" (err (failed (refused "no"))))"#,
            "error: adding: failed: refused: no (in need, module main)",
        ),
        ("(error-text)", "error: error-text expects one argument"),
    ] {
        eval(&mut s, source, expected);
    }
}

/// A builtin that copies costs steps by how much it copies, so the step limit bounds the
/// time a growing loop takes too (t-00265a).
#[test]
fn test_interpreter_copying_costs_steps() {
    let mut s = session();
    s.evaluate(
        "(define spin (lambda (n) (if (= n 0) 0 (spin (- n 1)))))
         (define fill (lambda (xs n) (if (= n 0) xs (fill (list-push xs n) (- n 1)))))
         (define grow (lambda (t n) (if (= n 0) t (grow (string-append t t) (- n 1)))))",
    )
    .unwrap();
    s.evaluate(
        "(define long (fill (list) 6400)) (define typed (fill (list-new s32) 6400))
         (define text (grow \"a\" 16)) (define vec (list->vector long))",
    )
    .unwrap();
    let padding = steps_needed(&mut s, "(spin 1000)");
    // The last 0 is a step, and takes the charge for what the call before it copied.
    let mut cost =
        |call: &str| steps_needed(&mut s, &format!("(begin (spin 1000) {call} 0)")) - padding;
    for (small, large, charge) in [
        ("(list-push (list) 1)", "(list-push long 1)", 100),
        ("(list-push (list-new s32) 1)", "(list-push typed 1)", 100),
        ("(cdr '(1))", "(cdr long)", 100),
        ("(cons 1 '())", "(cons 1 long)", 100),
        ("(vector->list (vector))", "(vector->list vec)", 100),
        (
            r#"(string-append "a" "b")"#,
            r#"(string-append text "b")"#,
            16,
        ),
        (
            r#"(substring "abc" 0 1)"#,
            "(substring text 0 (string-len text))",
            16,
        ),
        // These copy nothing.
        ("(length '(1))", "(length long)", 0),
        ("(list-get '(1) 0)", "(list-get long 0)", 0),
        (r#"(string-len "a")"#, "(string-len text)", 0),
    ] {
        let extra = cost(large) - cost(small);
        assert!(
            (extra - charge).abs() <= 4,
            "{large}: {extra} more steps, not {charge}"
        );
    }

    // A loop that keeps adding ends with an error, long before it has copied so much that
    // it meets Theater's time limit, which would end the session. It gets nowhere near as
    // far as one step a push would take it: about 160,000 items.
    eval(&mut s, "(step-limit 1000000)", "20000000");
    eval(&mut s, "(length (fill (list) 5000))", "5000");
    eval(
        &mut s,
        "(length (fill (list) 20000))",
        "error: evaluation step limit (in fill, module main)",
    );
}

#[test]
fn test_interpreter_step_limit() {
    let mut s = session();
    // The default is the most there is: the limit is for a loop that never ends (t-00265a).
    eval(&mut s, "(step-limit)", "20000000");
    eval(&mut s, "(step-limit 1000000)", "20000000");
    eval(
        &mut s,
        "(define spin (lambda (n) (if (= n 0) 0 (spin (- n 1)))))",
        "#<closure>",
    );
    // Past the limit: it fails, and succeeds once the limit is raised.
    eval(
        &mut s,
        "(spin 100000)",
        "error: evaluation step limit (in spin, module main)",
    );
    eval(&mut s, "(step-limit 2000000)", "1000000");
    eval(&mut s, "(step-limit)", "2000000");
    eval(&mut s, "(spin 100000)", "0");

    // A new limit waits for the next evaluation, so a loop can't raise its own.
    eval(&mut s, "(step-limit 1000000)", "2000000");
    eval(
        &mut s,
        "(begin (step-limit 2000000) (spin 100000))",
        "error: evaluation step limit (in spin, module main)",
    );
    eval(&mut s, "(spin 100000)", "0");

    // The limit can be lowered, and a session at the floor can still raise it.
    eval(&mut s, "(step-limit 1000)", "2000000");
    eval(
        &mut s,
        "(spin 1000)",
        "error: evaluation step limit (in spin, module main)",
    );
    eval(&mut s, "(step-limit 20000000)", "1000");

    for refused in ["20000001", "999", "0", "-1", "2147483647"] {
        eval(
            &mut s,
            &format!("(step-limit {refused})"),
            "error: step-limit expects a limit from 1000 to 20000000",
        );
    }
    eval(
        &mut s,
        "(step-limit 99999999999)",
        "error: integer out of s32 range",
    );
    eval(
        &mut s,
        "(step-limit \"many\")",
        "error: step-limit expects an integer limit",
    );
    eval(&mut s, "(step-limit)", "20000000");
}

// contract-out (docs/changes/WISP-COMPILER.md, M0): a contracted provide is
// checked on calls from another module, never within its own; a violation
// names who broke it.
#[test]
fn test_interpreter_contract_out_checks_between_modules() {
    let mut s = session();
    eval(
        &mut s,
        r#"(module m
             (provide (contract-out (echo (-> string string)) (liar (-> string string)) (boom (-> s32 s32)))
                      inside)
             (define echo (lambda (x) x))
             (define liar (lambda (x) 7))
             (define boom (lambda (x) (error "boom")))
             (define inside (lambda () (echo 5))))"#,
        "()",
    );
    eval(&mut s, "(require m)", "()");
    eval(&mut s, r#"(echo "a")"#, "\"a\"");
    // the caller's fault: an argument the contract refuses
    eval(
        &mut s,
        "(echo 5)",
        "error: echo: main passed s32 where string was promised (argument 1)",
    );
    eval(
        &mut s,
        r#"(echo "a" "b")"#,
        "error: echo: main passed 2 arguments where 1 were promised",
    );
    // the module's fault: a result the contract refuses
    eval(
        &mut s,
        r#"(liar "x")"#,
        "error: liar: m returned s32 where string was promised",
    );
    // an error from the function passes through, not as a violation
    eval(&mut s, "(boom 1)", "error: boom (in boom, module m)");
    // within the module there is no check (and no cost): inside passes echo a number
    eval(&mut s, "(inside)", "5");
    // a third module calling it is the one blamed
    eval(
        &mut s,
        "(module c (provide go) (require m) (define go (lambda () (echo 5))))",
        "()",
    );
    eval(&mut s, "(require c)", "()");
    eval(
        &mut s,
        "(go)",
        "error: echo: c passed s32 where string was promised (argument 1) (in go, module c)",
    );
}

#[test]
fn test_interpreter_contract_out_types() {
    let mut s = session();
    // one checker per contract, each answering "ok" if its argument is admitted
    eval(
        &mut s,
        r#"(module t
             (provide (contract-out
               (a-s32 (-> s32 string)) (a-s64 (-> s64 string)) (a-f64 (-> f64 string))
               (a-bool (-> bool string)) (a-string (-> string string)) (a-bytes (-> bytes string))
               (a-list (-> (list s32) string)) (a-option (-> (option string) string))
               (a-result (-> (result s32 string) string)) (a-tuple (-> (tuple s32 string) string))
               (a-point (-> point string)) (a-shape (-> shape string))
               (a-short (-> (and string (max-len 3)) string))
               (a-ab (-> (and string (one-of "a" "b")) string))
               (a-or (-> (or string (list string)) string)))
               point circle square)
             (record point (x s32) (y s32))
             (variant shape (circle s32) (square s32))
             (define ok (lambda (x) "ok"))
             (define a-s32 ok) (define a-s64 ok) (define a-f64 ok) (define a-bool ok)
             (define a-string ok) (define a-bytes ok) (define a-list ok) (define a-option ok)
             (define a-result ok) (define a-tuple ok) (define a-point ok) (define a-shape ok)
             (define a-short ok) (define a-ab ok) (define a-or ok))"#,
        "()",
    );
    eval(&mut s, "(require t)", "()");
    for (call, admitted) in [
        ("(a-s32 5)", true),
        ("(a-s32 \"5\")", false),
        ("(a-s64 5s64)", true),
        ("(a-s64 5)", true), // an s32 widens
        ("(a-s64 true)", false),
        ("(a-f64 1.5)", true),
        ("(a-f64 1)", false),
        ("(a-bool true)", true),
        ("(a-bool 1)", false),
        ("(a-string \"x\")", true),
        ("(a-string 1)", false),
        ("(a-bytes (string->bytes \"ab\"))", true),
        ("(a-bytes \"ab\")", false),
        ("(a-list (list 1 2))", true),
        ("(a-list (list))", true),
        ("(a-list (list 1 \"x\"))", false),
        ("(a-list 5)", false),
        ("(a-option (some string \"x\"))", true),
        ("(a-option (none string))", true),
        ("(a-option (some s32 1))", false),
        ("(a-result (ok 1))", true),
        ("(a-result (err \"bad\"))", true),
        ("(a-result (ok \"x\"))", false),
        ("(a-tuple (tuple 1 \"a\"))", true),
        ("(a-tuple (tuple \"a\" 1))", false),
        ("(a-tuple (list 1 \"a\"))", false), // an untyped list is not a tuple
        ("(a-point (point 1 2))", true),
        ("(a-point 5)", false),
        ("(a-shape (circle 1))", true),
        ("(a-shape (point 1 2))", false),
        ("(a-short \"abc\")", true),
        ("(a-short \"abcd\")", false),
        ("(a-ab \"a\")", true),
        ("(a-ab \"c\")", false),
        ("(a-or \"a\")", true),
        ("(a-or (list \"b\"))", true),
        ("(a-or 5)", false),
    ] {
        let got = s.evaluate(call).unwrap();
        if admitted {
            assert_eq!(got, "\"ok\"", "{call} should be admitted");
        } else {
            assert!(
                got.starts_with("error: ")
                    && got.contains(" main passed ")
                    && got.ends_with("was promised (argument 1)"),
                "{call} should be refused, got {got}"
            );
        }
    }
    // the message says what was passed and what was promised
    eval(
        &mut s,
        "(a-list (list 1 \"x\"))",
        "error: a-list: main passed (list s32 ...) where (list s32) was promised (argument 1)",
    );
}

#[test]
fn test_interpreter_contract_out_refuses_bad_contracts() {
    let mut s = session();
    eval(
        &mut s,
        "(module b1 (provide (contract-out (f string))) (define f 1))",
        "error: in (provide ...): contract-out: f: a contract here is (-> argument ... result), a value would cross the contract as a copy",
    );
    eval(
        &mut s,
        "(module b2 (provide (contract-out (f (-> (-> s32 s32) s32)))) (define f 1))",
        "error: in (provide ...): contract-out: f: a function contract can't be an argument's or a result's",
    );
    eval(
        &mut s,
        "(module b3 (provide (contract-out (f (-> (list) s32)))) (define f 1))",
        "error: in (provide ...): contract-out: f: list takes one contract",
    );
    // a type name is checked when the module's body is done (records may come after provide)
    eval(
        &mut s,
        "(module b4 (provide (contract-out (f (-> nosuch s32)))) (define f (lambda (x) 1)))",
        "error: contract-out: f: unknown type nosuch",
    );
}

#[test]
fn test_interpreter_contract_out_passes_on() {
    let mut s = session();
    eval(
        &mut s,
        "(module m (provide (contract-out (echo (-> string string)))) (define echo (lambda (x) x)))",
        "()",
    );
    // r re-provides m's echo; the wrapper goes with it, blaming against m's contract
    eval(&mut s, "(module r (require m) (provide echo))", "()");
    eval(&mut s, "(require r)", "()");
    eval(
        &mut s,
        "(echo 1)",
        "error: echo: main passed s32 where string was promised (argument 1)",
    );
    // a hand copy of an import is the wrapper too
    eval(&mut s, "(define copy echo)", "#<closure>");
    eval(
        &mut s,
        "(copy 1)",
        "error: echo: main passed s32 where string was promised (argument 1)",
    );
}

// The local host has no Theater. Its verbs, which (help) lists, answer an ordinary
// error rather than a wasm backtrace, and the standard library still loads.
#[test]
fn test_interpreter_theater_verbs_answer_plain_errors() {
    let mut s = session();
    for (source, import) in [
        ("(log \"hi\")", "theater:simple/self log"),
        ("(self)", "theater:simple/self self"),
        ("(now)", "theater:simple/timer now"),
        (
            "(fs-read \"notes.txt\")",
            "theater:simple/filesystem read-file",
        ),
        ("(describe \"x\")", "theater:simple/rpc describe"),
        ("(call \"x\" \"f\")", "theater:simple/rpc call"),
    ] {
        eval(
            &mut s,
            source,
            &format!(
                "(err \"{import} is not available in the local interpreter: it needs the theater-repl daemon\")"
            ),
        );
    }
    eval(
        &mut s,
        "(require gone \"no/such.wisp\")",
        "error: cannot load module gone: cannot read source: no/such.wisp",
    );
}

#[test]
fn test_interpreter_requires_the_standard_library() {
    let mut s = session();
    s.evaluate("(require list \"std/list.wisp\")").unwrap();
    eval(&mut s, "(map (lambda (x) (* x x)) (list 1 2 3))", "(1 4 9)");
    s.evaluate("(require str \"std/str.wisp\")").unwrap();
    s.evaluate("(require result \"std/result.wisp\")").unwrap();
    eval(&mut s, "(is-ok (ok 1))", "1");
}

// A module function that calls a missing verb returns to the caller's scope: a trap
// used to strand the session in the module, without its own definitions.
#[test]
fn test_interpreter_missing_verb_in_a_module_keeps_the_session() {
    let mut s = session();
    eval(&mut s, "(define mine 7)", "7");
    s.evaluate("(module m (provide note) (define note (lambda (x) (begin (log x) (self) x))))")
        .unwrap();
    s.evaluate("(require m)").unwrap();
    eval(
        &mut s,
        "(note 5)",
        "error: log expects a string message (in note, module m)",
    );
    eval(&mut s, "(note \"a\")", "\"a\"");
    eval(&mut s, "mine", "7");
}

#[test]
fn test_interpreter_errors_name_the_function_and_module() {
    let mut s = session();
    s.evaluate("(step-limit 1000000)").unwrap();
    for source in [
        "(define boom (lambda (x) (car x)))",
        "(define outer (lambda (x) (+ 1 (boom x))))",
        "(define tail (lambda (x) (boom x)))",
        "(define (looks x) missing)",
        "(define (arity x) (boom x x))",
        "(define make (lambda (n) (lambda (x) (+ n (car x)))))",
        "(define made (make 1))",
        "(define alias boom)",
        "(define anon (list (lambda (x) (car x))))",
        "(define (call f x) (+ 0 (f x)))",
        "(define wrapped (let (n 1) (lambda (x) (/ n x))))",
        "(define (spin n) (spin n))",
        "(define (deep n) (+ 1 (deep n)))",
        "(define (own) (error \"mine\"))",
    ] {
        let out = s.evaluate(source).unwrap();
        assert!(!out.starts_with("error"), "{source}: {out}");
    }
    let boom = "error: car/cdr expects a list (in boom, module main)";
    for (source, expected) in [
        ("(boom 5)", boom),
        ("(outer 5)", boom),
        // The function that failed, though a tail call left no frame of its caller.
        ("(tail 5)", boom),
        ("(alias 5)", boom),
        ("(call boom 5)", boom),
        (
            "(looks 1)",
            "error: unbound symbol: missing (in looks, module main)",
        ),
        // A wrong call is the caller's error.
        (
            "(arity 1)",
            "error: wrong number of arguments (in arity, module main)",
        ),
        (
            "(made 5)",
            "error: car/cdr expects a list (in make, module main)",
        ),
        (
            "((car anon) 5)",
            "error: car/cdr expects a list (in a lambda, module main)",
        ),
        (
            "(call (lambda (x) (car x)) 5)",
            "error: car/cdr expects a list (in a lambda, module main)",
        ),
        (
            "(wrapped 0)",
            "error: division by zero (in wrapped, module main)",
        ),
        (
            "(spin 1)",
            "error: evaluation step limit (in spin, module main)",
        ),
        (
            "(deep 1)",
            "error: evaluation nesting limit (in deep, module main)",
        ),
        ("(own)", "error: mine (in own, module main)"),
        // Top level: there is no function to name, whatever it is an argument to.
        ("(car 5)", "error: car/cdr expects a list"),
        ("(call boom (car 5))", "error: car/cdr expects a list"),
        ("(boom 1 2)", "error: wrong number of arguments"),
        // An error at top level leaves the next one placed.
        ("(outer 5)", boom),
    ] {
        eval(&mut s, source, expected);
    }
}

#[test]
fn test_interpreter_errors_in_special_forms_name_the_function() {
    let mut s = session();
    for (body, message) in [
        ("(if x)", "if expects condition, then, else"),
        ("(cond 5)", "cond expects clauses like (test body ...)"),
        ("(cond (else 1) (1 2))", "cond else must be the last clause"),
        ("(let (y))", "let expects a binding and a body"),
        ("(let (y) 1)", "invalid let binding or unsupported type"),
        ("(let ((y 1) (y 2)) y)", "duplicate let binding"),
        ("(let ((y 1) (5 2)) y)", "let expects a symbol"),
        ("(lambda (y y) y)", "duplicate parameter"),
        ("(define y 1)", "define is only supported at top level"),
        (
            "(record r (a s32))",
            "record is only supported at top level",
        ),
        ("(quote)", "quote expects one argument"),
        ("`(1 ,@x)", "unquote-splice expects a Lisp list"),
        ("(match x)", "match expects a value and arms"),
        (
            "(match x (a 1))",
            "match expects an option, result, variant, or record",
        ),
        (
            "(match (some s32 1) ((some a) a) ((nope) 1))",
            "unknown variant case in match: (nope)",
        ),
        (
            "(match (none s32) ((some a) a))",
            "no matching variant case",
        ),
        ("(some nosuch 1)", "unsupported element or payload type"),
        ("(global.get $nope)", "unknown global"),
        ("(x : nosuch)", "unsupported ascription type"),
        ("(and 1 (car x))", "car/cdr expects a list"),
        ("(x 1)", "value is not callable"),
        ("99999999999", "integer out of s32 range"),
    ] {
        s.evaluate(&format!("(define (f x) {body})")).unwrap();
        eval(
            &mut s,
            "(+ 1 (f 5))",
            &format!("error: {message} (in f, module main)"),
        );
    }
}

#[test]
fn test_interpreter_errors_name_typed_functions_and_modules() {
    let mut s = session();
    for source in [
        "(module lib (provide first-of hand checked (contract-out (promised (-> s32 s32)))) \
           (define (inner x) (car x)) (define (first-of x) (+ 1 (inner x))) \
           (define hand (list (lambda (x) (car x)))) (define (checked f) (f 5)) \
           (define (promised n) (car n)))",
        "(require lib)",
        "(fn half ((n s32)) s32 (/ n 0))",
        "(fn wrong ((n s32)) s32 \"text\")",
        "(fn pick ((x T)) T (where T) (begin (car 5) x))",
        "(trait (Show T) (fn render ((x T)) string))",
        "(instance (Show s32) (fn render ((x s32)) string (error \"no\")))",
        "(define (go x) (first-of x))",
        "(define (mine x) (cdr x))",
        "(define (promise x) (promised x))",
        "(define (misuse x) (half \"a\"))",
    ] {
        let out = s.evaluate(source).unwrap();
        assert!(!out.starts_with("error"), "{source}: {out}");
    }
    for (source, expected) in [
        (
            "(go 5)",
            "error: car/cdr expects a list (in inner, module lib)",
        ),
        (
            "((car hand) 5)",
            "error: car/cdr expects a list (in a lambda, module lib)",
        ),
        // Back in main, through a call from another module.
        (
            "(checked mine)",
            "error: car/cdr expects a list (in mine, module main)",
        ),
        (
            "(promise 5)",
            "error: car/cdr expects a list (in promised, module lib)",
        ),
        (
            "(promise \"a\")",
            "error: promised: main passed string where s32 was promised (argument 1) (in promise, module main)",
        ),
        ("(half 1)", "error: division by zero (in half, module main)"),
        ("(wrong 1)", "error: expected s32 (in wrong, module main)"),
        ("(misuse 1)", "error: expected s32 (in misuse, module main)"),
        (
            "(pick 1)",
            "error: car/cdr expects a list (in pick, module main)",
        ),
        ("(render 1)", "error: no (in render, module main)"),
    ] {
        eval(&mut s, source, expected);
    }
}

// ---- macros and modules (docs/proposals/WISP-MACRO-EXPORTS.md) --------------

/// A macro belongs to the module that declares it: a module can declare and use its own,
/// before or after the use, and neither the session nor another module sees it.
#[test]
fn test_interpreter_module_macros_are_private() {
    let mut s = session();
    eval(
        &mut s,
        "(module m (provide six dbl) (define six (twice 3)) (define-syntax twice (syntax-rules () ((_ x) (+ x x)))) (defmacro inc (x) `(+ ,x 1)) (define dbl (lambda (x) (inc (twice x)))))",
        "()",
    );
    eval(&mut s, "(require m) (list six (dbl 5))", "(6 11)");
    eval(&mut s, "(twice 3)", "error: unbound symbol: twice");
    // The session's own macros stop at a module's edge, both ways.
    eval(&mut s, "(defmacro here (x) `(+ ,x 1))", "()");
    eval(&mut s, "(here 1)", "2");
    eval(
        &mut s,
        "(module n (define y (here 1)))",
        "error: in (define y ...): unbound symbol: here",
    );
    // Procedural macros too, and a macro may use another.
    eval(
        &mut s,
        "(module p (provide n) (define-syntax add (syntax-case-lambda (stx) ((_ a b) #'(plus a b)))) (define-syntax plus (syntax-rules () ((_ a b) (+ a b)))) (define n (add 1 2))) (require p) n",
        "3",
    );
}

/// Each form is expanded just before it is evaluated, so a require brings macros to the
/// forms after it, in a module, a file or one line of input.
#[test]
fn test_interpreter_expands_form_by_form() {
    let mut s = session();
    eval(
        &mut s,
        "(module check (provide check) (define-syntax check (syntax-rules () ((_ e) (if e 1 0)))))",
        "()",
    );
    eval(&mut s, "(require check) (check (> 2 1))", "1");
    eval(
        &mut s,
        "(module app (provide test) (require (prefix-in c/ check)) (define test (lambda (x) (c/check (> x 0))))) (require app) (list (test 5) (test -5))",
        "(1 0)",
    );
    // An expansion failure keeps what ran before it, as an evaluation failure does, and a
    // bad declaration is refused before anything runs.
    eval(&mut s, "(define marker 1)", "1");
    eval(
        &mut s,
        "(define marker 2) (check)",
        "error: no matching syntax rule: check",
    );
    eval(&mut s, "marker", "2");
    eval(
        &mut s,
        "(define marker 3) (define-syntax bad)",
        "error: define-syntax expects name and transformer",
    );
    eval(&mut s, "marker", "2");
    // In a module the failure names its form.
    eval(
        &mut s,
        "(module bad (require check) (define x (check)))",
        "error: in (define x ...): no matching syntax rule: check",
    );
}

const CHECKER: &str = "(module check (provide check) (define fail (lambda (what) (list \"failed\" what))) (define-syntax report (syntax-rules () ((_ e) (fail 'e)))) (define-syntax check (syntax-rules () ((_ e) (if e 1 (report e))))))";

/// A name a macro introduces means what it means in the macro's own module: its private
/// functions and macros, whatever the importer calls them or has under the same names.
#[test]
fn test_interpreter_macro_names_resolve_at_home() {
    let mut s = session();
    eval(&mut s, CHECKER, "()");
    eval(
        &mut s,
        "(module app (provide test) (require (prefix-in c/ check)) (define fail 7) (define-syntax report (syntax-rules () ((_ e) 8))) (define test (lambda (x) (c/check (> x fail)))))",
        "()",
    );
    eval(
        &mut s,
        "(require app) (list (test 9) (test 1))",
        "(1 (\"failed\" (> x fail)))",
    );
    // The importer's locals, functions and core-form names don't capture it either.
    eval(
        &mut s,
        "(module logic (provide both) (define-syntax both (syntax-rules () ((_ a b) (and a b)))))",
        "()",
    );
    eval(
        &mut s,
        "(require logic) (define and (lambda (a b) 99)) (list (both 1 2) (and 1 2))",
        "(2 99)",
    );
    eval(&mut s, "(let (and 5) (both 1 2))", "2");
    // Home doesn't define it, so the importer's own is not found in its place.
    eval(
        &mut s,
        "(module gap (provide gap) (define-syntax gap (syntax-rules () ((_) step)))) (require gap) (define step 7) (gap)",
        "error: unbound symbol: step",
    );
    // A private helper stays private.
    eval(&mut s, "(fail 1)", "error: unbound symbol: fail");
}

/// What an exported macro declares where it is used works there: names the caller gives are
/// the caller's, and a type or trait the template names reaches the template's own uses.
#[test]
fn test_interpreter_imported_macros_declare_in_the_importer() {
    let mut s = session();
    eval(
        &mut s,
        "(module defs (provide def-const def-cell named-cell def-shape def-shown) \
           (define bump (lambda (x) (+ x 1))) \
           (define-syntax def-const (syntax-rules () ((_ n v) (begin (define tmp v) (define n (lambda () (bump tmp))))))) \
           (define-syntax named-cell (syntax-rules () ((_ n) (record n (x s32))))) \
           (define-syntax def-cell (syntax-rules () ((_ n) (begin (record cell (x s32)) (define n (cell.x (cell 4))))))) \
           (define-syntax def-shape (syntax-rules () ((_ n) (begin (variant shape (dot s32) (blank)) (define n (match (dot 6) ((dot v) v) ((blank) 0))))))) \
           (define-syntax def-shown (syntax-rules () ((_ n) (begin (trait (Shown T) (fn shown ((x T)) s32)) (instance (Shown s32) (fn shown ((x s32)) s32 (+ x 1))) (define n (shown 7)))))))",
        "()",
    );
    eval(&mut s, "(require defs) (def-const five 4) (five)", "5");
    eval(&mut s, "tmp", "error: unbound symbol: tmp");
    eval(&mut s, "(def-cell four) four", "4");
    // An introduced record stays private to its expansion. A caller-supplied
    // name makes the constructor and accessors available to the caller.
    eval(&mut s, "cell", "error: unbound symbol: cell");
    eval(&mut s, "cell.x", "error: unbound symbol: cell.x");
    eval(
        &mut s,
        "(named-cell cell) (def-cell again) (cell.x (cell 9))",
        "9",
    );
    eval(&mut s, "again", "4");
    eval(&mut s, "(def-shape six) six", "6");
    eval(&mut s, "(def-shown eight) eight", "8");
}

/// provide and require take a macro by name, with the import sets, clashes and re-exports
/// a function has.
#[test]
fn test_interpreter_macros_are_provided_and_required() {
    let mut s = session();
    eval(&mut s, CHECKER, "()");
    eval(
        &mut s,
        "(module other (provide check extra) (define-syntax check (syntax-rules () ((_ e) 2))) (define extra 3))",
        "()",
    );
    eval(
        &mut s,
        "(require check) (require other)",
        "error: conflicting import: check from check and other; rename one side, like (require (prefix-in other/ other)), or take only some names with only-in",
    );
    eval(&mut s, "extra", "error: unbound symbol: extra");
    eval(
        &mut s,
        "(require (prefix-in o/ (only-in other check))) (list (check 1) (o/check 1))",
        "(1 2)",
    );
    eval(
        &mut s,
        "(require (only-in other nope))",
        "error: only-in: module other does not provide nope",
    );
    // Passed on by a module that required it, it still belongs to its own.
    eval(
        &mut s,
        "(module between (require (prefix-in c/ check)) (provide c/check)) (module far (provide r) (require between) (define r (c/check false))) (require far) r",
        "(\"failed\" false)",
    );
    // Its own name in a pattern still matches under a prefix.
    eval(
        &mut s,
        "(module named (provide inc) (define-syntax inc (syntax-rules () ((inc x) (inc x 1)) ((inc x y) (+ x y))))) (require (prefix-in n/ named)) (n/inc 4)",
        "5",
    );
    // A session's later definition shadows an import, as it does a function's.
    eval(&mut s, "(define check (lambda (x) 40)) (check 1)", "40");
    eval(&mut s, "(require check) (check 1)", "1");
    eval(
        &mut s,
        "(define-syntax check (syntax-rules () ((_ e) 41))) (check 1)",
        "41",
    );
}

/// In one module a name is a macro or a define, a defmacro isn't provided, and a contract
/// is a function's.
#[test]
fn test_interpreter_provide_refuses_macros_it_cannot_export() {
    let mut s = session();
    eval(
        &mut s,
        "(module twice (provide x) (define-syntax x (syntax-rules () ((_) 1))) (define x 2))",
        "error: module twice has x as both a macro and a define",
    );
    eval(
        &mut s,
        "(module dm (provide inc) (defmacro inc (x) `(+ ,x 1)))",
        "error: in (provide inc): can't provide inc: a defmacro's names are looked up where it is used, so write it with define-syntax and syntax-rules",
    );
    eval(
        &mut s,
        "(module cm (provide (contract-out (m (-> s32 s32)))) (define-syntax m (syntax-rules () ((_ x) x))))",
        "error: in (provide ...): contract-out: m is a macro, which can't have a contract; provide it by name",
    );
    // A provided macro may use its module's defmacro, whose names then mean what they do there.
    eval(
        &mut s,
        "(module mix (provide safe) (define floor 10) (defmacro at-least (x) `(let (low floor) (if (< ,x low) low ,x))) (define-syntax safe (syntax-rules () ((_ e) (at-least e)))))",
        "()",
    );
    eval(
        &mut s,
        "(require mix) (define floor 0) (let (low 12) (list (safe low) (safe 3)))",
        "(12 10)",
    );
}

/// Providing a record provides its accessors, as a compiled module's requirer sees them
/// (t-060483): whatever the order of provide and record, under a prefix, and through a
/// module that provides a record it required.
#[test]
fn test_interpreter_a_provided_record_brings_its_accessors() {
    let mut s = session();
    eval(
        &mut s,
        "(module shapes (provide point origin) (record point (x s32) (y s32)) (record hidden (z s32)) (define origin (point 0 7)))",
        "()",
    );
    eval(&mut s, "(require shapes)", "()");
    eval(&mut s, "(+ (point.x (point 3 4)) (point.y origin))", "10");
    // a record that isn't provided stays the module's own
    eval(&mut s, "(hidden.z 1)", "error: unbound symbol: hidden.z");
    eval(&mut s, "(require (prefix-in s/ shapes))", "()");
    eval(&mut s, "(s/point.y (s/point 3 4))", "4");
    // only-in still takes just the names it is given
    eval(
        &mut s,
        "(module picks (provide y-of) (require (only-in shapes point.y)) (define y-of (lambda (p) (point.y p))))",
        "()",
    );
    eval(&mut s, "(require picks)", "()");
    eval(&mut s, "(y-of origin)", "7");
    eval(
        &mut s,
        "(module again (provide a/point) (require (prefix-in a/ shapes)))",
        "()",
    );
    eval(&mut s, "(require again)", "()");
    eval(&mut s, "(a/point.x (a/point 5 6))", "5");
}

/// Every type a host's record can have is one a Wisp record can have too, with a literal for
/// each unsigned type (t-a445ff).
#[test]
fn test_interpreter_unsigned_fields_and_literals() {
    let mut s = session();
    s.evaluate("(record counts (a u32) (b u16) (c u64) (d u8))")
        .unwrap();
    for (source, expected) in [
        ("0u32", "0u32"),
        ("4294967295u32", "4294967295u32"),
        ("65535u16", "65535u16"),
        ("255u8", "#<u8 255>"),
        ("(quote (1u32 2u16))", "(1u32 2u16)"),
        ("(+ 1u32 2u32)", "3u32"),
        ("(if 0u32 1 2)", "2"),
        ("(if 0u16 1 2)", "2"),
        (
            "(counts 1u32 2u16 3u64 4u8)",
            "(counts 1u32 2u16 3u64 #<u8 4>)",
        ),
        // a literal takes the field's type
        ("(counts.a (counts 1 2 3 4))", "1u32"),
        ("(counts.b (counts 1 2 3 4))", "2u16"),
        ("(counts \"x\" 2 3 4)", "error: expected u32"),
        ("(counts -1 2 3 4)", "error: integer out of u32 range"),
        ("(list-push (list-new u32) 7)", "#<list u32 (7u32)>"),
        ("(let (n : u16 7) n)", "7u16"),
        ("(some u16 7)", "(some 7u16)"),
    ] {
        eval(&mut s, source, expected);
    }
    for (source, expected) in [
        ("4294967296u32", "integer out of u32 range"),
        ("65536u16", "integer out of u16 range"),
        ("256u8", "integer out of u8 range"),
        ("-1u32", "integer out of u32 range"),
        ("5u33", "unsupported number literal"),
    ] {
        let got = s.evaluate(source).unwrap();
        assert!(got.contains(expected), "{source}: {got}");
    }
    s.evaluate("(trait (Eq T) (fn = ((a T) (b T)) s32))")
        .unwrap();
    s.evaluate("(derive Eq counts)").unwrap();
    eval(&mut s, "(= (counts 1 2 3 4) (counts 1 2 3 4))", "1");
    eval(&mut s, "(= (counts 1 2 3 4) (counts 1 2 4 4))", "0");
    // a global of one too
    s.evaluate("(global $n u32 mut 5)").unwrap();
    eval(&mut s, "(global.get $n)", "5u32");
}

/// A declaration that can't stand says which field and which type (t-a445ff).
#[test]
fn test_interpreter_declaration_errors_name_the_field() {
    let mut s = session();
    for (source, expected) in [
        (
            "(record a (n s32) (m list<nosuch>))",
            "error: m: unsupported type list<nosuch>",
        ),
        ("(record a (x u33))", "error: x: unsupported type u33"),
        ("(record a (5 s32))", "error: expected a name in (5 s32)"),
    ] {
        eval(&mut s, source, expected);
    }
}

/// A list made with `list` goes where a typed one is declared, if its items fit, and is one
/// from there on (t-c5cc8b).
#[test]
fn test_interpreter_untyped_lists_fit_typed_declarations() {
    let mut s = session();
    s.evaluate("(record team (members list<string>) (rows list<list<s32>>))")
        .unwrap();
    s.evaluate("(fn names ((xs list<string>)) list<string> (list \"z\"))")
        .unwrap();
    for (source, expected) in [
        (
            "(team.members (team (list \"x\" \"y\") (list)))",
            "#<list string (\"x\" \"y\")>",
        ),
        ("(team.members (team (list) (list)))", "#<list string ()>"),
        (
            "(team.rows (team (list) (list (list 1 2) (list))))",
            "#<list (list s32) (#<list s32 (1 2)> #<list s32 ()>)>",
        ),
        ("(names (list))", "#<list string (\"z\")>"),
        (
            "(let (b : list<u8> (list 1 255)) b)",
            "#<list u8 (#<u8 1> #<u8 255>)>",
        ),
        (
            "(list-push (list-new list<string>) (list \"a\"))",
            "#<list (list string) (#<list string (\"a\")>)>",
        ),
        // the same value as one built up from list-new
        (
            "(equal? (team (list \"x\") (list)) (team (list-push (list-new string) \"x\") (list-new list<s32>)))",
            "1",
        ),
        (
            "(team (list \"x\" 1) (list))",
            "error: expected list<string>",
        ),
        ("(team \"x\" (list))", "error: expected list<string>"),
        (
            "(let (b : list<u8> (list 256)) b)",
            "error: expected list<u8>",
        ),
        (
            "(let (r : result<list<string> s32> 1) r)",
            "error: expected result<list<string> s32>",
        ),
    ] {
        eval(&mut s, source, expected);
    }
}

/// A pattern's part can be a pattern: the arm is taken if it matches there too (t-43897d).
/// Compiled, the same: tests/wisp_compiler.rs, nested_patterns_match_compiled.
#[test]
fn test_interpreter_match_nested_patterns() {
    let mut s = session();
    s.evaluate("(record point (x s32) (y s32)) (variant shape (dot point) (blank))")
        .unwrap();
    for (source, expected) in [
        (
            "(match (ok (point 3 4)) ((ok (point a b)) (+ a b)) ((err e) 0))",
            "7",
        ),
        (
            "(match (err \"x\") ((ok (point a b)) (+ a b)) ((err e) e))",
            "\"x\"",
        ),
        (
            "(match (dot (point 3 4)) ((dot (point a b)) (list a b)) ((blank) 0))",
            "(3 4)",
        ),
        (
            "(match (ok (some (point 3 4))) ((ok (some (point a b))) (- a b)) ((ok (none)) 0))",
            "-1",
        ),
        // an arm that doesn't match inside passes on to the next, and a name takes anything
        ("(match (ok (none)) ((ok (some n)) n) ((ok (none)) 5))", "5"),
        (
            "(match (ok (err 2)) ((ok (ok n)) n) ((ok other) other))",
            "(err 2)",
        ),
        (
            "(match (ok (none)) ((ok (some n)) n))",
            "error: no matching variant case",
        ),
        // a closure keeps a nested binding
        (
            "((match (ok (some 2)) ((ok (some n)) (lambda (x) (+ x n)))) 40)",
            "42",
        ),
        // a pattern that can't be is named
        (
            "(match (ok 1) ((ok 7) 1))",
            "error: match expects a name or a pattern, not 7: (ok 7)",
        ),
        (
            "(match (ok (some 1)) ((ok (some \"x\")) 1))",
            "error: match expects a name or a pattern, not \"x\": (some \"x\")",
        ),
        (
            "(match (ok 1) ((ok ()) 1))",
            "error: match expects a case pattern: ()",
        ),
        (
            "(match (ok 1) (ok 1))",
            "error: match expects a case pattern: ok",
        ),
        (
            "(match (ok (point 1 2)) ((ok (point a a)) 1))",
            "error: duplicate binding in match: (ok (point a a))",
        ),
        (
            "(match (ok (point 1 2)) ((err e) 1) ((ok (circle r)) 1))",
            "error: unknown variant case in match: (circle r)",
        ),
        (
            "(match (ok (point 1 2)) ((ok (point a)) 1))",
            "error: wrong number of pattern bindings: (point a)",
        ),
        (
            "(match (ok 1) ((ok (point a b)) 1))",
            "error: match expects an option, result, variant, or record: (point a b)",
        ),
    ] {
        eval(&mut s, source, expected);
    }
    // a macro's own names stay its own in a nested pattern
    s.evaluate("(define-syntax first-of (syntax-rules () ((_ e body) (match e ((ok (point tmp y)) (+ tmp body)) ((err x) 0)))))")
        .unwrap();
    eval(
        &mut s,
        "(let (tmp 40) (first-of (ok (point 2 0)) tmp))",
        "42",
    );
}

/// `_` in a pattern takes any field and binds nothing, so a pattern can have several
/// (t-c53965). Compiled, the same: tests/wisp_compiler.rs, wildcards_match_compiled.
#[test]
fn test_interpreter_match_wildcards() {
    let mut s = session();
    s.evaluate("(record point (x s32) (y s32)) (record line (from point) (to point))")
        .unwrap();
    for (source, expected) in [
        ("(match (point 1 2) ((point _ _) 1))", "1"),
        ("(match (point 1 2) ((point _ y) y))", "2"),
        ("(match (point 1 2) ((point x _) x))", "1"),
        (
            "(match (ok (point 1 2)) ((ok (point _ _)) 7) ((err _) 0))",
            "7",
        ),
        // the names around them still get their own fields
        (
            "(match (line (point 1 2) (point 3 4)) ((line (point _ b) (point c _)) (list b c)))",
            "(2 3)",
        ),
        (
            "(match (line (point 1 2) (point 3 4)) ((line _ (point _ d)) d))",
            "4",
        ),
        // it binds nothing: a `_` from outside is still that one
        ("(let (_ 5) (match (ok 1) ((ok _) _)))", "5"),
        ("(match (ok 1) ((ok _) _))", "error: unbound symbol: _"),
        // a name twice is still refused
        (
            "(match (line (point 1 2) (point 3 4)) ((line (point _ a) (point _ a)) 1))",
            "error: duplicate binding in match: (line (point _ a) (point _ a))",
        ),
    ] {
        eval(&mut s, source, expected);
    }
    // and in a macro's template
    s.evaluate("(define-syntax second-of (syntax-rules () ((_ e) (match e ((line (point _ _) (point _ y)) y)))))")
        .unwrap();
    eval(&mut s, "(second-of (line (point 1 2) (point 3 4)))", "4");
}

/// (help) gives the step limit a session starts with (t-43897d).
#[test]
fn test_interpreter_help_names_the_step_limit() {
    let mut s = session();
    let limit = s.evaluate("(step-limit)").unwrap();
    let help = s.evaluate("(help)").unwrap();
    assert!(
        help.contains(&format!("handler call (default and most {limit})")),
        "{help}"
    );
}

#[test]
fn live_module_edit_preserves_state_and_refreshes_direct_imports() {
    let mut s = session();
    eval(
        &mut s,
        r#"(module points
        (provide score cache entries)
        (define cache (hash-map))
        (define (entries) (map-count cache))
        (define bonus 2)
        (define (score n) (if (<= n 0) 0 (+ bonus (score (- n 1))))))"#,
        "()",
    );
    eval(&mut s, "(require points)", "()");
    eval(
        &mut s,
        "(module game (require (prefix-in p/ points)) (provide run) (define (run n) (p/score n)))",
        "()",
    );
    eval(&mut s, "(require game)", "()");
    eval(&mut s, r#"(map-set! cache "round" 1) (run 3)"#, "6");
    eval(&mut s, "(in-module points (define bonus 5))", "()");
    eval(&mut s, "(run 3)", "15");
    eval(
        &mut s,
        "(in-module points (define (score n) (+ bonus n)))",
        "()",
    );
    eval(&mut s, "(list (score 3) (run 3) (entries))", "(8 8 1)");
    eval(&mut s, "bonus", "error: unbound symbol: bonus");
}

#[test]
fn live_module_edit_restores_context_after_failure() {
    let mut s = session();
    eval(
        &mut s,
        "(module m (provide x) (define x 3)) (require m)",
        "()",
    );
    for bad in [
        "(in-module missing (define x 4))",
        "(in-module m (define x unknown))",
        "(in-module m (define typo 1))",
        "(in-module m (provide x))",
    ] {
        assert!(s.evaluate(bad).unwrap().starts_with("error:"), "{bad}");
        eval(&mut s, "x", "3");
    }
}

#[test]
fn live_module_edit_uses_target_macros_and_protects_live_bindings() {
    let mut s = session();
    eval(
        &mut s,
        "(define-syntax scale (syntax-rules () ((_ x) (* 2 x))))",
        "()",
    );
    eval(
        &mut s,
        "(module m (provide f cache)
        (define-syntax scale (syntax-rules () ((_ x) (* 3 x))))
        (define cache (hash-map))
        (define (f x) x)) (require m)",
        "()",
    );
    eval(&mut s, "(module client (require m))", "()");
    eval(&mut s, "(in-module m (define (f x) (scale x)))", "()");
    eval(&mut s, "(list (f 4) (scale 4))", "(12 8)");
    for bad in [
        "(in-module client (define f 0))",
        "(in-module m (define cache (vector 1)))",
        "(module another (in-module m (define f 0)))",
        "(in-module m (define (f x) (scale x x)))",
    ] {
        assert!(s.evaluate(bad).unwrap().starts_with("error:"), "{bad}");
        eval(&mut s, "(list (f 4) (scale 4))", "(12 8)");
    }
}

#[test]
fn nested_cond_keeps_the_unused_call_reading_deferred() {
    let mut s = session();
    let nested = (0..24).fold("42".to_owned(), |body, _| format!("(cond (begin {body}))"));
    eval(
        &mut s,
        &format!("(define (f begin) {nested}) (f true)"),
        "42",
    );
    eval(&mut s, "(define (cond x) x) (f false)", "42");
}

#[test]
fn cond_changes_from_clause_to_call_without_reloading_the_caller() {
    let mut s = session();
    eval(&mut s, "(define (f if) (cond (if true 7 8))) (f true)", "8");
    eval(&mut s, "(define (cond x) x) (f true)", "7");
}

#[test]
fn lexical_resolution_preserves_data_and_late_bound_calls() {
    let mut s = session();
    eval(
        &mut s,
        "(define (make x) (lambda (y) (combine x y)))",
        "#<closure>",
    );
    eval(&mut s, "(define use (make 10))", "#<closure>");
    eval(&mut s, "(define (combine x y) (+ x y)) (use 3)", "13");
    eval(&mut s, "(define (combine x y) (- x y)) (use 3)", "7");
    eval(
        &mut s,
        "(let (x 9) `((let (x 1) x) ,x ,(let (x 2) x)))",
        "((let (x 1) x) 9 2)",
    );
    eval(
        &mut s,
        "(let (and (lambda (x y) (+ x y))) (and 20 22))",
        "42",
    );
}

#[test]
fn live_edits_respect_binding_ownership() {
    let mut s = session();
    eval(
        &mut s,
        "(module points (provide score) (define (score n) n)) (require points) (define (score n) 999) (in-module points (define (score n) 1)) (score 3)",
        "999",
    );
    eval(&mut s, "(in-module points (discard)) (score 3)", "999");
    eval(&mut s, "(require points) (score 3)", "999");
}

#[test]
fn live_edits_cannot_replace_constructors() {
    let mut s = session();
    eval(
        &mut s,
        "(module r (provide pt mk) (record pt (x s32)) (define (mk) (pt 1)))",
        "()",
    );
    assert!(
        s.evaluate("(in-module r (define pt 3))")
            .unwrap()
            .starts_with("error:")
    );
    eval(&mut s, "(require r) (pt.x (mk))", "1");
}

#[test]
fn live_edits_keep_captured_state() {
    let mut s = session();
    let hit = r#"(define hit (let (c (hash-map "n" 0)) (lambda () (begin (map-set! c "n" (+ 1 (match (map-get c "n") ((some v) v) ((none) 0)))) (match (map-get c "n") ((some v) v) ((none) 0))))))"#;
    eval(
        &mut s,
        &format!(
            "(module m (provide hit) {hit} (define nested (list (hash-map)))) (require m) (hit)"
        ),
        "1",
    );
    eval(&mut s, &format!("(in-module m {hit}) (hit)"), "2");
    for edit in ["(define (hit) 0)", "(define nested 0)"] {
        assert!(
            s.evaluate(&format!("(in-module m {edit})"))
                .unwrap()
                .starts_with("error:")
        );
    }
    eval(&mut s, "(hit)", "3");
}

#[test]
fn record_fields_are_data() {
    let mut s = session();
    eval(&mut s, "(record node (let list<s32>) (b s32))", "()");
}

/// Compare the same edit with one caller and with many callers. Keep compilation
/// and Wasmtime instantiation out of the samples. Run with --ignored --nocapture.
#[test]
#[ignore]
fn measure_live_edit_latency() {
    use std::time::Instant;
    for callers in [1, 100] {
        let mut s = session();
        let mut source = String::from(
            "(module points (provide score) (define bonus 2) (define (score n) (* n bonus))",
        );
        for i in 1..callers {
            source.push_str(&format!(" (define (caller{i} n) (* n bonus))"));
        }
        source.push_str(") (require points)");
        let start = Instant::now();
        eval(&mut s, &source, "()");
        let load = start.elapsed();
        let mut samples = Vec::new();
        for i in 0..101 {
            let (edit, result) = if i % 2 == 0 {
                ("(in-module points (define bonus 5))", "15")
            } else {
                ("(in-module points (define bonus 2))", "6")
            };
            let start = Instant::now();
            eval(&mut s, edit, "()");
            let elapsed = start.elapsed();
            eval(&mut s, "(score 3)", result);
            if i > 0 {
                samples.push(elapsed);
            }
        }
        samples.sort_unstable();
        println!(
            "callers={callers} load={load:?} median={:?} p95={:?}",
            samples[49], samples[94]
        );
    }
}

#[test]
fn live_edits_preflight_discard_and_allow_literal_data() {
    let mut s = session();
    eval(
        &mut s,
        r#"(module labels (provide get title) (define title "a")
        (define k 0) (define (get) k)) (require labels)
        (in-module labels (define title "b"))
        (in-module labels (define title '(a b)))
        (in-module labels (define title (list 1 "two")))
        (in-module labels (define title (some "three")))
        (in-module labels (define title "c"))
        (in-module labels (define k (hash-map)))
        (map-set! (get) "a" 1) title"#,
        r#""c""#,
    );
    for cmd in ["(discard k)", "(discard)"] {
        let result = s.evaluate(&format!("(in-module labels {cmd})")).unwrap();
        assert!(result.contains("explicit reset"), "{result}");
        eval(
            &mut s,
            r#"(list title (map-get (get) "a"))"#,
            r#"("c" (some 1))"#,
        );
    }
    eval(&mut s, "(in-module labels (discard title)) title", r#""a""#);
}

#[test]
fn resolved_declarations_ignore_caller_types() {
    let mut s = session();
    eval(
        &mut s,
        r#"(module a
        (provide box mk un read-pt pts (contract-out (make (-> s32 pt)) (take (-> pt s32))))
        (record pt (x s32)) (record box (p pt))
        (define (mk n) (pt n)) (define (make n) (pt n))
        (define (take p) (pt.x p))
        (fn un ((p pt)) s32 (pt.x p))
        (define (read-pt p) (pt.x (box.p p)))
        (define-syntax pts (syntax-rules () ((_) (list-new pt)))))
        (require a) (module other (record pt (y s32)))
        (read-pt (box (mk 1)))"#,
        "1",
    );
    eval(&mut s, "(record pt (z s32)) (read-pt (box (mk 2)))", "2");
    eval(&mut s, "(take (make 4))", "4");
    eval(&mut s, "(un (mk 4))", "4");
    eval(&mut s, "(list-len (list-push (pts) (mk 5)))", "1");
    for bad in [
        "(box (pt 1))",
        "(un (pt 1))",
        "(take (pt 1))",
        "(list-push (pts) (pt 1))",
    ] {
        let got = s.evaluate(bad).unwrap();
        assert!(got.starts_with("error:"), "{bad}: {got}");
    }
}

#[test]
fn reset_is_explicit_and_shadow_conflicts_name_the_session() {
    let mut s = session();
    eval(
        &mut s,
        r#"(module m (provide g) (define k 0) (define (g) k))
        (require m) (in-module m (define k (string-append "a" "b"))) (g)"#,
        r#""ab""#,
    );
    assert!(
        s.evaluate("(in-module m (reset))")
            .unwrap()
            .contains("reset expects a definition name")
    );
    assert!(
        s.evaluate("(in-module m (discard))")
            .unwrap()
            .contains("(reset k)")
    );
    eval(&mut s, "(in-module m (reset k)) (g)", "0");
    eval(&mut s, "(in-module m (define k 1)) (g)", "1");
    let msg = s
        .evaluate("(define (g) 999) (module b (provide g) (define (g) 2)) (require b)")
        .unwrap();
    assert!(msg.contains("session defines g"), "{msg}");
    eval(&mut s, "(g)", "999");
}

#[test]
fn typed_macro_records_resolve_before_validation() {
    let mut s = session();
    eval(
        &mut s,
        r#"(module typed-maker (provide build)
      (define-syntax build (syntax-rules ()
       ((_ make un empty) (begin (record pt (x s32))
          (fn make ((v s32)) pt (pt v))
          (fn un ((p pt)) s32 (pt.x p))
          (define (empty) (list-new pt)))))))
      (require typed-maker) (build make-a read-a empty-a)
      (build make-b read-b empty-b) (read-a (make-a 7))"#,
        "7",
    );
    eval(&mut s, "(empty-a)", "#<list pt ()>");
    eval(&mut s, "(read-b (make-b 9))", "9");
    let msg = s.evaluate("(read-a (make-b 8))").unwrap();
    assert!(
        msg.contains("expected pt") && !msg.contains("syntax:"),
        "{msg}"
    );
}

#[test]
fn saved_function_and_saved_caller_follow_different_bindings() {
    let mut s = session();
    eval(
        &mut s,
        "(module math (provide f) (define bonus 2) (define (f x) (+ x bonus)))
         (require (prefix-in m/ math))
         (define saved m/f)
         (define (call x) (m/f x))
         (define bonus 100)
         (list (saved 3) (call 3))",
        "(5 5)",
    );
    eval(&mut s, "(in-module math (define bonus 5)) (saved 3)", "8");
    eval(
        &mut s,
        "(in-module math (define (f x) (* x bonus)))
         (list (m/f 3) (saved 3) (call 3))",
        "(15 8 15)",
    );
}

#[test]
fn saved_caller_observes_new_local_owner_of_import_and_builtin() {
    let mut s = session();
    eval(
        &mut s,
        "(module helpers (provide score) (define (score x) (+ x 1)))
         (require helpers)
         (define (call x) (+ (score x) 10))
         (define saved call)
         (saved 2)",
        "13",
    );
    eval(&mut s, "(define (score x) (* x 3)) (saved 2)", "16");
    eval(&mut s, "(define (+ x y) (- x y)) (saved 2)", "-4");
}
