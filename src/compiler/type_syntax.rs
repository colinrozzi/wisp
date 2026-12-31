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
    use crate::shared_syntax::{FAILS, READS};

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
}
