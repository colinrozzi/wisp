//! What Granite and Wisp have in common in how source is read, as tables of examples:
//! `<>` types, strings and their escapes, raw strings. Granite's tokenizer and Wisp's
//! reader (`wisp/interpreter/reader.wisp`) are two programs, and a test on each side
//! holds it to these, so the languages can't drift apart. A change here is a change to
//! both.

/// Source, and the same forms written without `<>` or raw strings. Both readers are held to these.
pub const READS: &[(&str, &str)] = &[
    // Type arguments.
    ("list<T>", "(list T)"),
    ("list<option<T>>", "(list (option T))"),
    (
        "result<tuple<s32 string> list<option<u8>>>",
        "(result (tuple s32 string) (list (option u8)))",
    ),
    ("(xs list<T>)", "(xs (list T))"),
    ("(xs : list<T>)", "(xs : (list T))"),
    (
        "result<\n  s32 ; the answer >\n  string\n>",
        "(result s32 string)",
    ),
    ("vector->list<T>", "(vector->list T)"),
    (
        "(variant box<T> (full T)) (instance Add<s32> x)",
        "(variant (box T) (full T)) (instance (Add s32) x)",
    ),
    // Either spelling inside the other.
    ("list<(option T)>", "(list (option T))"),
    ("(list option<T>)", "(list (option T))"),
    ("list<(option list<T>)>", "(list (option (list T)))"),
    // Function types.
    ("fn<T -> T>", "(-> T T)"),
    ("fn<T U -> list<V>>", "(-> T U (list V))"),
    ("fn<fn<T -> U> T -> U>", "(-> (-> T U) T U)"),
    ("fn<-> s32>", "(-> s32)"),
    ("fn< -> s32 >", "(-> s32)"),
    ("list<fn<T -> T>>", "(list (-> T T))"),
    // Every other angle bracket is part of a symbol.
    ("(< a b)", "(< a b)"),
    ("(<= a b)", "(<= a b)"),
    ("(> a b)", "(> a b)"),
    ("(>= a b)", "(>= a b)"),
    ("(< list<T> b)", "(< (list T) b)"),
    ("(<) (>) (<<) (<=>)", "(<) (>) (<<) (<=>)"),
    ("(-> T T)", "(-> T T)"),
    ("(a -> b)", "(a -> b)"),
    ("(string->bytes s)", "(string->bytes s)"),
    ("(vector->list v)", "(vector->list v)"),
    ("(list <T>)", "(list <T>)"),
    ("(list < T >)", "(list < T >)"),
    ("\"list<T>\"", "\"list<T>\""),
    ("; list<T\n(a)", "(a)"),
    ("list<(> a b)>", "(list (> a b))"),
    ("list<(string->bytes a)>", "(list (string->bytes a))"),
    // Type parameters on a function's name go in its where clause.
    (
        "(fn map<T> ((f fn<T -> T>)) list<T> (map f))",
        "(fn map ((f (-> T T))) (list T) (where T) (map f))",
    ),
    (
        "(fn pair<T U> () : T (g))",
        "(fn pair () : T (where T U) (g))",
    ),
    (
        "(fn sum<T> () : T (where Add<T> Zero<T>) (g))",
        "(fn sum () : T (where (Add T) (Zero T)) (g))",
    ),
    (
        "(fn f<T U> () T (where Add<T>) (g))",
        "(fn f () T (where U (Add T)) (g))",
    ),
    ("(fn f<T> () T (where T) (g))", "(fn f () T (where T) (g))"),
    (
        "(export (fn id<T> ((x T)) T x))",
        "(export (fn id ((x T)) T (where T) x))",
    ),
    ("(fn (f T) () T (g))", "(fn (f T) () T (g))"),
    // Here the last item is the body, whatever it calls.
    (
        "(fn f<T> () T (where 1))",
        "(fn f () T (where T) (where 1))",
    ),
    // Macros can unquote inside a type.
    ("`(xs list<,t>)", "`(xs (list ,t))"),
    ("`tuple<,a ,@rest>", "`(tuple ,a ,@rest)"),
    ("`(fn f<,t> () ,t 1)", "`(fn f () ,t (where ,t) 1)"),
    // Raw strings: exactly the text between the quotes.
    (r###"#""#"###, r#""""#),
    (r###"(f #"name = "x""# y)"###, r#"(f "name = \"x\"" y)"#),
    (r###"#"C:\new \"q\" \"#"###, r#""C:\\new \\\"q\\\" \\""#),
    ("#\"one\n  (two ; three\n\"#", r#""one\n  (two ; three\n""#),
    (r###"##"a "# b"## c"###, r##""a \"# b" c"##),
    ("###\"\"## \"\"###", "\"\\\"## \\\"\""),
    (r###"#"é — "ü""#"###, r#""é — \"ü\"""#),
    // Escapes, and a string over two lines.
    (r#""\x41\x7e\n""#, r#""A~\n""#),
    ("\"a\nb\"", r#""a\nb""#),
    // It ends at the first `"#`, and what follows is the next form.
    (r###"(#"a"#b #"c"##"d"#)"###, r#"("a" b "c" "d")"#),
    // Every other `#` is what it was.
    ("(#a ## #<b>)", "(#a ## #<b>)"),
];

const COMMA: &str = "type arguments are separated by spaces, not commas";
const ARROW: &str = "'->' needs a space on each side, as in fn<s32 -> s32>";
const FN_TYPE: &str = "a function type is written fn<argument ... -> result>";

/// Source that neither reader accepts, the message, and the line and column it names.
pub const FAILS: &[(&str, &str, usize, usize)] = &[
    (
        "(xs list<T)",
        "missing '>': the type arguments of 'list<' are never closed",
        1,
        5,
    ),
    (
        "(fn f ()\n  option<list<T> x)",
        "missing '>': the type arguments of 'option<' are never closed",
        2,
        3,
    ),
    (
        "(list<option<T)",
        "missing '>': the type arguments of 'option<' are never closed",
        1,
        7,
    ),
    (
        "list<T",
        "missing '>': the type arguments of 'list<' are never closed",
        1,
        1,
    ),
    (
        "(a< b)",
        "missing '>': the type arguments of 'a<' are never closed",
        1,
        2,
    ),
    (
        "(x list<T>>)",
        "unexpected '>': no type is open here",
        1,
        11,
    ),
    (
        "list<T>x",
        "expected a space after the '>' that ends a type",
        1,
        8,
    ),
    ("(a list<>)", "'list<>' has no type arguments", 1, 4),
    ("result<s32, string>", COMMA, 1, 11),
    ("result<s32,string>", COMMA, 1, 11),
    ("result<list<s32>, string>", COMMA, 1, 17),
    ("fn<T->T>", ARROW, 1, 5),
    ("fn<T ->T>", ARROW, 1, 6),
    ("fn<T ->>", ARROW, 1, 6),
    ("fn<>", FN_TYPE, 1, 1),
    ("fn<T>", FN_TYPE, 1, 1),
    ("fn<T -> U V>", FN_TYPE, 1, 1),
    ("fn<T -> U -> V>", FN_TYPE, 1, 1),
    (
        "(a list<T -> T>)",
        "'->' belongs in a function type: fn<argument ... -> result>",
        1,
        4,
    ),
    (
        "(fn f<Add<T>> () T x)",
        "a type parameter is a plain name; constraints go in (where ...)",
        1,
        5,
    ),
    (
        "(fn f<T> () T)",
        "a function with type parameters is written (fn name<T> (params) result body)",
        1,
        5,
    ),
    ("(f x))", "unexpected closing parenthesis", 1, 6),
    (r#"(f "a\qb")"#, "unknown string escape", 1, 6),
    (r#""\xg1""#, "\\x escape needs two hex digits", 1, 2),
    (r#""a\x4""#, "\\x escape needs two hex digits", 1, 3),
    (r#""\x""#, "\\x escape needs two hex digits", 1, 2),
    (
        "(f\n  \"a\nb)",
        "unterminated string: the one that opens here is never closed",
        2,
        3,
    ),
    (
        "(f\n  #\"a\nb)",
        "unterminated raw string: no '\"#' closes the one that opens here",
        2,
        3,
    ),
    (
        "##\"a\"#",
        "unterminated raw string: no '\"##' closes the one that opens here",
        1,
        1,
    ),
];
