use super::*;

// `<>` type arguments, read as the lists the rest of the compiler already knows:
//   list<T>                        -> (list T)
//   fn<T U -> V>                   -> (-> T U V)
//   (fn f<T> (params) ret body)    -> (fn f (params) ret (where T) body)
// The tokenizer decides which `<` opens type arguments and which `>` closes them. The
// Wisp interpreter's reader (wisp/interpreter/reader.wisp) follows the same rules.

/// Whether the token at `pos` is a name with a `<` right after it.
pub(crate) fn opens_type(tokens: &[Token], pos: usize) -> bool {
    matches!(
        tokens.get(pos + 1).map(|t| &t.kind),
        Some(TokenKind::TypeOpen)
    )
}

/// Read `name<a b>` at `pos` as the list `(name a b)`, and `fn<a -> b>` as `(-> a b)`.
pub(crate) fn parse_type_args(
    tokens: &[Token],
    pos: usize,
) -> std::result::Result<(SExpr, usize), CompileError> {
    let TokenKind::Symbol(name) = &tokens[pos].kind else {
        unreachable!("only a name opens type arguments");
    };
    let name_span = &tokens[pos].span;
    let mut args: Vec<SExpr> = Vec::new();
    let mut i = pos + 2;
    let end = loop {
        match tokens.get(i).map(|t| (&t.kind, &t.span)) {
            Some((TokenKind::TypeClose, span)) => break span,
            Some((TokenKind::RParen, _)) | None => {
                let mut opener = name_span.clone();
                opener.length += 1;
                return Err(CompileError::new(
                    format!("missing '>': the type arguments of '{name}<' are never closed"),
                    opener,
                )
                .with_note(
                    "a '<' right after a name opens type arguments; a comparison is (< a b)",
                ));
            }
            Some(_) => {
                let (arg, next) = parse_sexpr(tokens, i)?;
                args.push(arg);
                i = next;
            }
        }
    };
    let span = name_span.merge(end);
    let is_arrow = |e: &SExpr| matches!(e, SExpr::Sym(s, _) if s == "->");
    let head = if name == "fn" {
        // The one arrow is second to last. It moves to the front.
        let arrow = args.iter().position(is_arrow);
        if arrow.is_none() || arrow != args.len().checked_sub(2) || is_arrow(&args[args.len() - 1])
        {
            return Err(CompileError::new(
                "a function type is written fn<argument ... -> result>",
                name_span.clone(),
            ));
        }
        args.remove(args.len() - 2)
    } else {
        if args.is_empty() {
            return Err(CompileError::new(
                format!("'{name}<>' has no type arguments"),
                name_span.clone(),
            ));
        }
        if args.iter().any(is_arrow) {
            return Err(CompileError::new(
                "'->' belongs in a function type: fn<argument ... -> result>",
                name_span.clone(),
            ));
        }
        SExpr::Sym(name.clone(), name_span.clone())
    };
    args.insert(0, head);
    Ok((SExpr::List(args, span), i + 1))
}

/// Turn the items of `(fn name<T U> (params) [:] ret [(where ...)] body)`, whose name was
/// read as `(name T U)`, into the form without `<>`: the type parameters go in the `where`
/// clause, except those a constraint there already names.
pub(crate) fn type_params_to_where(
    mut items: Vec<SExpr>,
) -> std::result::Result<Vec<SExpr>, CompileError> {
    let SExpr::List(mut type_params, span) = items.remove(1) else {
        unreachable!("name<...> reads as a list");
    };
    let name = type_params.remove(0);
    if !type_params
        .iter()
        .all(|p| matches!(p, SExpr::Sym(..) | SExpr::Unquote(..)))
    {
        return Err(CompileError::new(
            "a type parameter is a plain name; constraints go in (where ...)",
            span,
        ));
    }
    items.insert(1, name);
    // Where `fn_shape` looks for the clause: after the return type, before a body.
    let at = if items.get(3).is_some_and(is_colon) {
        5
    } else {
        4
    };
    let is_where = |e: &SExpr| matches!(e, SExpr::List(w, _) if head_sym(w) == Some("where"));
    if at >= items.len() {
        return Err(CompileError::new(
            "a function with type parameters is written (fn name<T> (params) result body)",
            span,
        ));
    }
    if at + 1 < items.len() && is_where(&items[at]) {
        if let SExpr::List(clause, _) = &mut items[at] {
            type_params.retain(|p| !clause[1..].iter().any(|entry| names_param(entry, p)));
            clause.splice(1..1, type_params);
        }
    } else {
        type_params.insert(0, SExpr::Sym("where".into(), span.clone()));
        items.insert(at, SExpr::List(type_params, span));
    }
    Ok(items)
}

/// Whether `entry` of a `where` clause, `T` or `(Trait T ...)`, names the type parameter.
fn names_param(entry: &SExpr, param: &SExpr) -> bool {
    let SExpr::Sym(param, _) = param else {
        return false;
    };
    let is_param = |e: &SExpr| matches!(e, SExpr::Sym(s, _) if s == param);
    match entry {
        SExpr::List(constraint, _) => constraint.iter().skip(1).any(is_param),
        entry => is_param(entry),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every form in `source`, written out as lists.
    fn read(source: &str) -> std::result::Result<String, String> {
        let tokens = tokenize(source);
        let mut forms = Vec::new();
        let mut pos = 0;
        while pos < tokens.len() {
            let (form, next) = parse_sexpr(&tokens, pos).map_err(|e| e.to_string())?;
            forms.push(show(&form));
            pos = next;
        }
        Ok(forms.join(" "))
    }

    fn show(form: &SExpr) -> String {
        match form {
            SExpr::Sym(s, _) => s.clone(),
            SExpr::Int { value, .. } => value.to_string(),
            SExpr::Str(s, _) => format!("{s:?}"),
            SExpr::List(items, _) => {
                let items: Vec<String> = items.iter().map(show).collect();
                format!("({})", items.join(" "))
            }
            SExpr::Quasiquote(inner, _) => format!("`{}", show(inner)),
            SExpr::Unquote(inner, _) => format!(",{}", show(inner)),
            SExpr::UnquoteSplice(inner, _) => format!(",@{}", show(inner)),
            other => panic!("unexpected form {other:?}"),
        }
    }

    /// Source, and the same forms written without `<>` or raw strings. Both readers are held to these.
    const READS: &[(&str, &str)] = &[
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
    const FAILS: &[(&str, &str, usize, usize)] = &[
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

    #[test]
    fn granite_reads_angle_brackets_as_lists() {
        for (source, expected) in READS {
            assert_eq!(read(source).as_deref(), Ok(*expected), "{source}");
        }
        // Only a name opens type arguments. (Wisp refuses 5< as a number.)
        assert_eq!(read("(5< a)").as_deref(), Ok("(5< a)"));
    }

    #[test]
    fn granite_says_what_is_wrong_and_where() {
        for (source, message, line, column) in FAILS {
            let expected = format!("{message} at line {line}, column {column}");
            assert_eq!(read(source), Err(expected), "{source}");
        }
    }

    /// The Wisp interpreter has its own reader, so hold it to the same tables.
    #[test]
    fn wisp_reads_them_the_same_way() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR"));
        let wasm = compile(
            &root.join("wisp/interpreter/evaluator.wisp"),
            &root.join(format!("target/type-syntax/{}/wisp", std::process::id())),
            EmitOptions::default(),
        )
        .unwrap()
        .wasm;
        let image = crate::interpreter::InterpreterImage::load(wasm).unwrap();
        let mut session = image.session().unwrap();
        let mut quoted = |forms: &str| session.evaluate(&format!("(quote ({forms}))")).unwrap();
        for (source, expected) in READS {
            let forms = quoted(source);
            assert!(!forms.starts_with("error"), "{source}: {forms}");
            assert_eq!(forms, quoted(expected), "{source}");
        }
        for (source, message, line, column) in FAILS {
            let error = session.evaluate(source).unwrap();
            let expected = format!("line {line}, column {column}: {message}");
            assert!(error.contains(&expected), "{source}: {error}");
        }
    }
}
