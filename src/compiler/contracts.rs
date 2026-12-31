use super::*;

// Contracts on functions: `(requires c ...)` and `(ensures (r) c ...)`, between the return
// type and the body (docs/proposals/VERIFICATION.md §2). This file is what is particular to
// them: their operators, parsing them, their types and the purity check. contract_checks.rs
// checks them at run time, by writing them into the program as code; nothing proves one yet.
//
// The conditions are ordinary expressions plus `ContractOp`'s forms. Those are read only
// inside a contract (`CompileContext::within_contract`), where they come before any function,
// trait method or macro of the same name: `+` in a contract is always the unbounded one.
//
// Not to be confused with a Wisp module's contract-out (wisp/compiler/src/contract.rs).

/// The contract of a function.
#[derive(Debug, Clone, Default)]
pub struct Contract {
    /// What the caller must make true.
    pub requires: Vec<Condition>,
    /// The name `ensures` gives the result.
    pub result: Option<String>,
    /// What holds on return, over the parameters and the result.
    pub ensures: Vec<Condition>,
}

/// One condition of a clause.
#[derive(Debug, Clone)]
pub struct Condition {
    /// Keeps its locations (`Expr::At`), which `Program::strip_locations` takes off
    /// function bodies.
    pub expr: Expr,
    /// As written, on one line, for a failure to name it by.
    pub text: String,
    /// Where: `file:line:column`, the file without its folders, so that a build doesn't
    /// depend on where it was made.
    pub place: String,
}

/// An operator that only contracts have (`Expr::Contract`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ContractOp {
    And,
    Or,
    Not,
    /// `(==> a b)`
    Implies,
    /// `(== a b)`: the same value, structurally; between integers, the same number.
    Same,
    /// `+ - *` on unbounded integers. `(- a)` negates.
    Add,
    Sub,
    Mul,
    /// Comparisons of integers of any type, chained: `(<= 0 i n)`.
    Lt,
    Le,
    Gt,
    Ge,
    /// `(forall (i lo hi) c)`, for lo <= i < hi, with the arguments lo, hi and c; or
    /// `(forall (x xs) c)`, for each element, with the arguments xs and c.
    Forall(String),
    /// `exists`, with the same two shapes.
    Exists(String),
}

impl ContractOp {
    /// The operator written `head`. A quantifier's variable is filled in by the parser.
    pub(crate) fn named(head: &str) -> Option<ContractOp> {
        Some(match head {
            "and" => ContractOp::And,
            "or" => ContractOp::Or,
            "not" => ContractOp::Not,
            "==>" => ContractOp::Implies,
            "==" => ContractOp::Same,
            "+" => ContractOp::Add,
            "-" => ContractOp::Sub,
            "*" => ContractOp::Mul,
            "<" => ContractOp::Lt,
            "<=" => ContractOp::Le,
            ">" => ContractOp::Gt,
            ">=" => ContractOp::Ge,
            "forall" => ContractOp::Forall(String::new()),
            "exists" => ContractOp::Exists(String::new()),
            _ => return None,
        })
    }

    fn name(&self) -> &'static str {
        match self {
            ContractOp::And => "and",
            ContractOp::Or => "or",
            ContractOp::Not => "not",
            ContractOp::Implies => "==>",
            ContractOp::Same => "==",
            ContractOp::Add => "+",
            ContractOp::Sub => "-",
            ContractOp::Mul => "*",
            ContractOp::Lt => "<",
            ContractOp::Le => "<=",
            ContractOp::Gt => ">",
            ContractOp::Ge => ">=",
            ContractOp::Forall(_) => "forall",
            ContractOp::Exists(_) => "exists",
        }
    }

    /// Its result: an unbounded integer for arithmetic, else a bool.
    pub(crate) fn result_type(&self) -> Type {
        match self {
            ContractOp::Add | ContractOp::Sub | ContractOp::Mul => Type::Int,
            _ => Type::Bool,
        }
    }

    pub(crate) fn is_quantifier(&self) -> bool {
        matches!(self, ContractOp::Forall(_) | ContractOp::Exists(_))
    }

    /// Whether its operands are values to compare or compute with, so that one's type can
    /// settle another's (a literal's, say).
    pub(crate) fn relates_values(&self) -> bool {
        !matches!(
            self,
            ContractOp::And | ContractOp::Or | ContractOp::Not | ContractOp::Implies
        ) && !self.is_quantifier()
    }
}

/// For a back-end's matches: `Type::Int` and `Expr::Contract` are only in contracts, which
/// are code by then.
pub(crate) fn contract_only() -> ! {
    unreachable!("a contract's int or operator outside a contract")
}

/// True for a `(requires ...)` or `(ensures ...)` form.
pub(crate) fn is_contract_clause(form: &SExpr) -> bool {
    matches!(form, SExpr::List(items, _)
        if matches!(head_sym(items), Some("requires" | "ensures")))
}

/// How many contract clauses `items` starts with: `requires`, then `ensures`, each optional
/// and followed by something more (the body, which could itself be a call to a function of
/// either name).
pub(crate) fn contract_clauses(items: &[SExpr]) -> usize {
    let mut n = 0;
    for clause in ["requires", "ensures"] {
        if n + 1 < items.len()
            && matches!(&items[n], SExpr::List(c, _) if head_sym(c) == Some(clause))
        {
            n += 1;
        }
    }
    n
}

/// The error for a `fn` form `fn_shape` can't read.
pub(crate) fn malformed_fn(what: &str, span: &Span, ctx: &CompileContext) -> anyhow::Error {
    ctx.error_with_note(
        what,
        span,
        "expected: (fn name ((param : type) ...) [:] return-type [(where ...)] \
         [(requires condition ...)] [(ensures (result) condition ...)] body)",
    )
}

/// Parse a function's contract clauses, `params` being its parameters.
pub(crate) fn parse_contract(
    clauses: &[SExpr],
    params: &[Binding],
    functions: &HashMap<String, Signature>,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
    ctx: &CompileContext,
) -> Result<Contract> {
    let mut contract = Contract::default();
    for clause in clauses {
        let SExpr::List(items, span) = clause else {
            unreachable!("fn_shape gives only (requires ...) and (ensures ...)")
        };
        let ensures = head_sym(items) == Some("ensures");
        let mut vars = params.to_vec();
        let mut conditions = &items[1..];
        if ensures {
            let Some(SExpr::List(result, _)) = conditions.first() else {
                return Err(malformed_ensures(span, ctx));
            };
            let [SExpr::Sym(name, name_span)] = result.as_slice() else {
                return Err(malformed_ensures(span, ctx));
            };
            let binding = Binding::new(name.clone(), name_span.scopes.clone());
            if params
                .iter()
                .any(|p| p.mangled_name() == binding.mangled_name())
            {
                return Err(ctx.error(
                    format!("'{name}' names both the result and a parameter"),
                    name_span,
                ));
            }
            contract.result = Some(binding.mangled_name());
            vars.push(binding);
            conditions = &conditions[1..];
        }
        if conditions.is_empty() {
            return Err(if ensures {
                malformed_ensures(span, ctx)
            } else {
                ctx.error_with_note(
                    "'requires' has no condition",
                    span,
                    "expected: (requires condition ...)",
                )
            });
        }
        let conditions = ctx.within_contract(|| {
            conditions
                .iter()
                .map(|c| {
                    let (text, place) = ctx.quote(c, span);
                    let expr = parse_expr(c, &vars, functions, records, variants, ctx)?;
                    Ok(Condition { expr, text, place })
                })
                .collect::<Result<Vec<_>>>()
        })?;
        if ensures {
            contract.ensures = conditions;
        } else {
            contract.requires = conditions;
        }
    }
    Ok(contract)
}

/// The longest text of a condition a failure shows.
const LONGEST_TEXT: usize = 200;

impl CompileContext {
    /// `condition`'s text on one line and its place. One written by a macro has no text of
    /// its own in the source: it is shown expanded, at its `clause`.
    fn quote(&self, condition: &SExpr, clause: &Span) -> (String, String) {
        let source = self.source_text(condition);
        let span = match &source {
            Some(_) => condition.span(),
            None => clause,
        };
        let mut text = source.unwrap_or_else(|| show(condition));
        if let Some((end, _)) = text.char_indices().nth(LONGEST_TEXT) {
            text.truncate(end);
            text.push_str("...");
        }
        let path = &self.sources.borrow()[span.source].1;
        let file = Path::new(path).file_name();
        let file = file.map_or_else(|| path.clone(), |f| f.to_string_lossy().into_owned());
        (text, format!("{file}:{}:{}", span.line, span.column))
    }

    /// The source `e` was read from, without its comments and line breaks. None if it isn't
    /// all in one place: a macro's template, with its unquotes.
    fn source_text(&self, e: &SExpr) -> Option<String> {
        let span = e.span();
        let sources = self.sources.borrow();
        let mut lines = sources[span.source].0.lines();
        let first = lines.nth(span.line.checked_sub(1)?)?;
        let start = first.char_indices().nth(span.column.checked_sub(1)?)?.0;
        let first = &first[start..];
        if !matches!(e, SExpr::List(..)) {
            return Some(first.chars().take(span.length).collect());
        }
        let mut text = String::new();
        let (mut depth, mut in_string) = (0, false);
        for line in std::iter::once(first).chain(lines) {
            let mut chars = line.chars();
            while let Some(c) = chars.next() {
                if in_string {
                    text.push(c);
                    match c {
                        '\\' => text.extend(chars.next()),
                        '"' => in_string = false,
                        _ => {}
                    }
                    continue;
                }
                match c {
                    ';' => break,
                    '`' | ',' => return None,
                    c if c.is_whitespace() => {
                        if !text.ends_with(' ') {
                            text.push(' ');
                        }
                        continue;
                    }
                    '"' => in_string = true,
                    '(' => depth += 1,
                    ')' => depth -= 1,
                    _ => {}
                }
                text.push(c);
                if depth == 0 {
                    return (c == ')').then_some(text);
                }
            }
            if in_string {
                text.push_str("\\n");
            } else if !text.ends_with(' ') {
                text.push(' ');
            }
        }
        None
    }
}

/// An S-expression as text.
fn show(e: &SExpr) -> String {
    let quoted = |mark: &str, e: &SExpr| format!("{mark}{}", show(e));
    match e {
        SExpr::Sym(name, _) => name.clone(),
        SExpr::Int { value, .. } => value.to_string(),
        SExpr::Float { value, .. } => value.to_string(),
        SExpr::Str(s, _) => format!("{s:?}"),
        SExpr::Bytes(b, _) => format!("{:?}", String::from_utf8_lossy(b)),
        SExpr::List(items, _) => {
            let items: Vec<String> = items.iter().map(show).collect();
            format!("({})", items.join(" "))
        }
        SExpr::Quasiquote(e, _) => quoted("`", e),
        SExpr::Unquote(e, _) => quoted(",", e),
        SExpr::UnquoteSplice(e, _) => quoted(",@", e),
        SExpr::SyntaxQuote(e, _) => quoted("#'", e),
        SExpr::Quasisyntax(e, _) => quoted("#`", e),
        SExpr::Unsyntax(e, _) => quoted("#,", e),
        SExpr::UnsyntaxSplice(e, _) => quoted("#,@", e),
    }
}

fn malformed_ensures(span: &Span, ctx: &CompileContext) -> anyhow::Error {
    ctx.error_with_note(
        "'ensures' must name the result, then say what holds of it",
        span,
        "expected: (ensures (result) condition ...)",
    )
}

/// Parse `(op ...)`, inside a contract.
#[allow(clippy::too_many_arguments)]
pub(crate) fn parse_contract_op(
    op: ContractOp,
    items: &[SExpr],
    span: &Span,
    vars: &[Binding],
    functions: &HashMap<String, Signature>,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
    ctx: &CompileContext,
) -> Result<Expr> {
    let name = op.name();
    let parse =
        |e: &SExpr, vars: &[Binding]| parse_expr(e, vars, functions, records, variants, ctx);
    if op.is_quantifier() {
        let malformed = || {
            ctx.error_with_note(
                format!("invalid '{name}'"),
                span,
                format!(
                    "expected: ({name} (i low high) condition), for low <= i < high, \
                     or ({name} (x list) condition)"
                ),
            )
        };
        let [_, SExpr::List(binder, _), body] = items else {
            return Err(malformed());
        };
        let [SExpr::Sym(var, var_span), range @ ..] = binder.as_slice() else {
            return Err(malformed());
        };
        if !matches!(range.len(), 1 | 2) || is_colon(&range[0]) {
            return Err(malformed());
        }
        let mut args = range
            .iter()
            .map(|e| parse(e, vars))
            .collect::<Result<Vec<_>>>()?;
        let binding = Binding::new(var.clone(), var_span.scopes.clone());
        let var = binding.mangled_name();
        let mut inner = vars.to_vec();
        inner.push(binding);
        args.push(parse(body, &inner)?);
        let op = match op {
            ContractOp::Forall(_) => ContractOp::Forall(var),
            _ => ContractOp::Exists(var),
        };
        return Ok(Expr::Contract { op, args });
    }
    let count = items.len() - 1;
    let (fits, wants) = match op {
        ContractOp::And | ContractOp::Or => (count >= 1, "at least 1 condition"),
        ContractOp::Not => (count == 1, "1 condition"),
        ContractOp::Implies => (count == 2, "2 conditions"),
        ContractOp::Same => (count == 2, "2 values"),
        ContractOp::Sub => (count >= 1, "at least 1 integer"),
        _ => (count >= 2, "at least 2 integers"),
    };
    if !fits {
        return Err(ctx.error(
            format!("in a contract, '{name}' takes {wants}, got {count}"),
            span,
        ));
    }
    let args = items[1..]
        .iter()
        .map(|e| parse(e, vars))
        .collect::<Result<Vec<_>>>()?;
    Ok(Expr::Contract { op, args })
}

/// The integer types: the machine ones and a contract's unbounded `int`.
pub(crate) fn is_integer(ty: &Type) -> bool {
    matches!(
        ty,
        Type::S32 | Type::S64 | Type::U8 | Type::U16 | Type::U32 | Type::U64 | Type::Int
    )
}

/// The type of a value that is an `a` or a `b` (an `if`'s branches, a `match`'s arms): the
/// same type, or `int` if one is an `int` and the other an integer. Only a contract has an
/// `int`, so elsewhere the two must be the same.
pub(crate) fn join_types(a: &Type, b: &Type) -> Option<Type> {
    if a == b {
        return Some(a.clone());
    }
    let has_int = *a == Type::Int || *b == Type::Int;
    (has_int && is_integer(a) && is_integer(b)).then_some(Type::Int)
}

fn is_condition(ty: &Type) -> bool {
    matches!(ty, Type::Bool | Type::S32)
}

/// `check_expr` with these variables.
type CheckIn<'a> = dyn Fn(&Expr, &HashMap<String, Type>) -> Result<Type> + 'a;

/// `check_expr` in some scope, with one more variable if given.
type CheckWith<'a> = dyn Fn(&Expr, Option<(&str, Type)>) -> Result<Type> + 'a;

/// The type of `(op args ...)`, `check` being `check_expr` in this scope with these
/// additional variables.
pub(crate) fn check_contract_op(op: &ContractOp, args: &[Expr], check: &CheckWith) -> Result<Type> {
    let name = op.name();
    match op {
        ContractOp::And | ContractOp::Or | ContractOp::Not | ContractOp::Implies => {
            for arg in args {
                let ty = check(arg, None)?;
                if !is_condition(&ty) {
                    bail_at!(
                        arg,
                        "'{}' takes conditions, bool or s32 (0/1), got {:?}",
                        name,
                        ty
                    );
                }
            }
        }
        ContractOp::Same => {
            let (left, right) = (check(&args[0], None)?, check(&args[1], None)?);
            if left != right && !(is_integer(&left) && is_integer(&right)) {
                bail_at!(
                    &args[1],
                    "'==' compares two values of one type, or two integers, got {:?} and {:?}",
                    left,
                    right
                );
            }
        }
        ContractOp::Forall(var) | ContractOp::Exists(var) => {
            let (body, range) = args.split_last().expect("a quantifier has a body");
            let var_ty = match range {
                [low, high] => {
                    let mut types = Vec::new();
                    for bound in [low, high] {
                        let ty = check(bound, None)?;
                        if !is_integer(&ty) {
                            bail_at!(bound, "'{}' bounds must be integers, got {:?}", name, ty);
                        }
                        types.push(ty);
                    }
                    // What lies between two values of one machine type is of that type.
                    if types[0] == types[1] {
                        types.remove(0)
                    } else {
                        Type::Int
                    }
                }
                [list] => match check(list, None)? {
                    Type::List(element) => *element,
                    other => bail_at!(
                        list,
                        "'{}' ranges over a list or between two integers, got {:?}",
                        name,
                        other
                    ),
                },
                _ => unreachable!("a quantifier's range is a list or two bounds"),
            };
            let ty = check(body, Some((var, var_ty)))?;
            if !is_condition(&ty) {
                bail_at!(
                    body,
                    "'{}' takes a condition, bool or s32 (0/1), got {:?}",
                    name,
                    ty
                );
            }
        }
        _ => {
            for arg in args {
                let ty = check(arg, None)?;
                if !is_integer(&ty) {
                    let hint = match ty {
                        Type::F32 | Type::F64 => {
                            "; for floats use the instructions, such as f64.lt"
                        }
                        _ => "",
                    };
                    bail_at!(
                        arg,
                        "in a contract, '{}' takes integers, got {:?}{}",
                        name,
                        ty,
                        hint
                    );
                }
            }
        }
    }
    Ok(op.result_type())
}

/// Check a function's contract: every condition is one, and has no effect. `check` is
/// `check_expr` with these variables.
pub(crate) fn check_contract(func: &Function, prog: &Program, check: &CheckIn) -> Result<()> {
    let contract = &func.contract;
    let params = func.params.iter();
    let mut env: HashMap<String, Type> = params.map(|p| (p.name.clone(), p.ty.clone())).collect();
    check_conditions("requires", &contract.requires, func, prog, &env, check)?;
    if let Some(result) = &contract.result {
        env.insert(result.clone(), func.return_type.clone());
    }
    check_conditions("ensures", &contract.ensures, func, prog, &env, check)
}

fn check_conditions(
    clause: &str,
    conditions: &[Condition],
    func: &Function,
    prog: &Program,
    env: &HashMap<String, Type>,
    check: &CheckIn,
) -> Result<()> {
    for condition in conditions.iter().map(|c| &c.expr) {
        let ty = check(condition, env)?;
        if !is_condition(&ty) {
            bail_at!(
                condition,
                "'{}' of function '{}' takes conditions, bool or s32 (0/1), got {:?}",
                clause,
                func.name,
                ty
            );
        }
        if let Some((loc, effect)) = effect(condition, prog, true, &mut HashSet::new()) {
            let err = anyhow!(
                "'{}' of function '{}' must have no effect, but it {}",
                clause,
                func.name,
                effect
            );
            return Err(match loc {
                Some(loc) => at(loc, err),
                None => err,
            });
        }
    }
    Ok(())
}

/// Why evaluating `e` isn't pure, if it isn't, and where in `e` that is: it changes
/// something, or its value depends on more than its variables and the globals. What it calls
/// counts too. `in_contract` is false inside a called function, which may consume linear
/// values of its own. Whether `e` terminates isn't asked: that needs `decreases`.
fn effect<'a>(
    e: &'a Expr,
    prog: &'a Program,
    in_contract: bool,
    seen: &mut HashSet<&'a str>,
) -> Option<(Option<Loc>, String)> {
    let here = match e {
        Expr::At { loc, expr } => {
            return effect(expr, prog, in_contract, seen)
                .map(|(inner, why)| (inner.or(Some(*loc)), why));
        }
        Expr::GlobalSet { name, .. } => Some(format!("sets global '{name}'")),
        Expr::RawInvoke { module, import, .. } => {
            Some(format!("calls the import '{module}/{import}'"))
        }
        Expr::ListSetInPlace { .. }
        | Expr::ListPushInPlace { .. }
        | Expr::ListTruncateInPlace { .. } => Some("changes a list in place".to_string()),
        Expr::HeapAlloc { .. }
        | Expr::HeapFree { .. }
        | Expr::HeapStats
        | Expr::AnyAddr { .. }
        | Expr::AnyFromAddr { .. }
        | Expr::StringAddr { .. }
        | Expr::StringFromAddr { .. } => Some("uses raw memory".to_string()),
        Expr::WasmInstr { name, .. }
            if name.starts_with("memory.") || name.contains(".load") || name.contains(".store") =>
        {
            Some(format!("uses raw memory ('{name}')"))
        }
        Expr::WithCap { cap, .. } => Some(format!("mints the capability '{cap}'")),
        Expr::ReleaseCap { .. } => Some("releases a capability".to_string()),
        Expr::Call { name, .. } => match prog.functions.iter().find(|f| f.name == *name) {
            None => Some(format!("calls the import '{name}'")),
            Some(f) => {
                let consumed = f
                    .params
                    .iter()
                    .find(|p| stronger(p.mult, type_mult(&p.ty)) != Multiplicity::Un);
                match consumed {
                    Some(p) if in_contract => {
                        Some(format!("calls '{name}', which consumes its '{}'", p.name))
                    }
                    _ if seen.insert(name) => effect(&f.body, prog, false, seen)
                        .map(|(_, why)| format!("calls '{name}', which {why}")),
                    _ => None,
                }
            }
        },
        _ => None,
    };
    if let Some(why) = here {
        return Some((None, why));
    }
    expr_children(e)
        .into_iter()
        .find_map(|child| effect(child, prog, in_contract, seen))
}
