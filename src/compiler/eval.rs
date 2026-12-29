//! The tree-walking back-end: evaluate a typed `Expr` directly, as the dual of
//! codegen. Both consume the same `Program` from `analyze`, so interpreted code
//! goes through the exact front/middle (and type system) the compiler uses.
//!
//! This covers the pure functional core — scalars, ADTs, `match`, functions,
//! `let`/`if`, lists, strings, and the wasm arithmetic/comparison/conversion
//! instructions. Raw-memory ops (`heap-alloc`, loads/stores, `*-addr`), the `any`
//! dynamic bridge, and host calls (`raw-invoke`) are codegen-only and are reported
//! as unsupported here; they belong to the REPL-migration step, not pure eval.

use super::*;
use std::borrow::Cow;
use std::cell::RefCell;
use std::collections::HashMap;
use std::fmt;

/// A runtime value produced by `eval`. `s32`/`s64`, and `u8`/`u16`, which fit in them, are
/// `Int`; `u32`, `u64` and `bool` are their own; `f32`/`f64` are `Float`.
#[derive(Debug, Clone, PartialEq)]
pub enum Value {
    Int(i64),
    U32(u32),
    U64(u64),
    Bool(bool),
    Float(f64),
    Str(String),
    Unit,
    /// A variant case: the case name and its payload values.
    Variant {
        case: String,
        payload: Vec<Value>,
    },
    /// A record: its type name and field values (in declaration order).
    Record {
        name: String,
        fields: Vec<Value>,
    },
    Tuple(Vec<Value>),
    List(Vec<Value>),
    Opt(Option<Box<Value>>),
    Res(std::result::Result<Box<Value>, Box<Value>>),
}

impl Value {
    /// The integer constant `value` (a `u64` as its bits) as a value of type `ty`.
    fn from_int(value: i64, ty: &Type) -> Value {
        match ty {
            Type::U32 => Value::U32(value as u32),
            Type::U64 => Value::U64(value as u64),
            Type::Bool => Value::Bool(value != 0),
            _ => Value::Int(value),
        }
    }

    /// The integer in an integer-family scalar, a `u64` as its bits.
    pub(crate) fn int_bits(&self) -> Option<i64> {
        match self {
            Value::Int(n) => Some(*n),
            Value::U32(n) => Some(*n as i64),
            Value::U64(n) => Some(*n as i64),
            Value::Bool(b) => Some(*b as i64),
            _ => None,
        }
    }
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Int(n) => write!(f, "{n}"),
            Value::U32(n) => write!(f, "{n}"),
            Value::U64(n) => write!(f, "{n}"),
            Value::Bool(b) => write!(f, "{b}"),
            Value::Float(x) => write!(f, "{x}"),
            Value::Str(s) => write!(f, "{s:?}"),
            Value::Unit => write!(f, "()"),
            Value::Variant { case, payload } if payload.is_empty() => write!(f, "({case})"),
            Value::Variant { case, payload } => {
                write!(f, "({case}")?;
                for v in payload {
                    write!(f, " {v}")?;
                }
                write!(f, ")")
            }
            Value::Record { name, fields } => {
                write!(f, "({name}")?;
                for v in fields {
                    write!(f, " {v}")?;
                }
                write!(f, ")")
            }
            Value::Tuple(vs) | Value::List(vs) => {
                write!(f, "(")?;
                for (i, v) in vs.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{v}")?;
                }
                write!(f, ")")
            }
            Value::Opt(None) => write!(f, "(none)"),
            Value::Opt(Some(v)) => write!(f, "(some {v})"),
            Value::Res(Ok(v)) => write!(f, "(ok {v})"),
            Value::Res(Err(v)) => write!(f, "(err {v})"),
        }
    }
}

/// A sink for host-interface calls encountered during eval. A call to an imported
/// function — `(write-line msg)` for an `(import … write-line …)` — dispatches here
/// with the interface, name, and argument values. The REPL daemon implements this
/// to reach the live Theater runtime; tests implement it to capture effects. This
/// is the eval dual of codegen's host-import ABI, at the `Value` level (no CGRF).
pub trait Host {
    fn call(&mut self, module: &str, name: &str, args: &[Value]) -> Result<Value>;
}

/// The default host: there is none, so any import call errors.
pub struct NullHost;
impl Host for NullHost {
    fn call(&mut self, module: &str, name: &str, _args: &[Value]) -> Result<Value> {
        bail!("eval: no host available for import {}/{}", module, name)
    }
}

struct EvalCtx<'a> {
    funcs: HashMap<&'a str, &'a Function>,
    records: HashMap<&'a str, &'a RecordDef>,
    imports: HashMap<&'a str, &'a Import>,
    globals: RefCell<HashMap<String, Value>>,
    depth: RefCell<usize>,
    host: RefCell<&'a mut dyn Host>,
}

const MAX_DEPTH: usize = 50_000;

/// Evaluate a nullary entry function of an already-analyzed program. The dual of
/// codegen: the same typed `Program` either back-end consumes. Import calls
/// dispatch to `host`.
pub(crate) fn eval_program(prog: &Program, entry: &str, host: &mut dyn Host) -> Result<Value> {
    let entry = prog
        .functions
        .iter()
        .find(|f| f.name == entry)
        .ok_or_else(|| anyhow!("eval: no entry function '{}'", entry))?;
    let ectx = EvalCtx {
        funcs: prog
            .functions
            .iter()
            .map(|f| (f.name.as_str(), f))
            .collect(),
        records: prog.records.iter().map(|r| (r.name.as_str(), r)).collect(),
        imports: prog.imports.iter().map(|i| (i.name.as_str(), i)).collect(),
        globals: RefCell::new(
            prog.globals
                .iter()
                .map(|g| (g.name.clone(), Value::from_int(g.init_value, &g.ty)))
                .collect(),
        ),
        depth: RefCell::new(0),
        host: RefCell::new(host),
    };
    eval_expr(&ectx, &entry.body, &HashMap::new())
}

/// Run the shared pipeline on `src` and evaluate its nullary `test-func`, with no
/// host (import calls error).
pub fn eval_source(src: &str) -> Result<Value> {
    eval_source_with_host(src, &mut NullHost)
}

/// Like `eval_source`, but import calls dispatch to `host` — the seam where eval'd
/// code reaches the live runtime (store/tcp/print/...).
pub fn eval_source_with_host(src: &str, host: &mut dyn Host) -> Result<Value> {
    eval_source_entry_with_host(src, Path::new("."), "test-func", host)
}

/// Analyze `src` (resolving `(include …)` relative to `base_dir`) and evaluate its
/// nullary entry function `entry`, dispatching import calls to `host`. This is the
/// general entry point `wisp eval <file>` runs on — pick the file's directory as
/// `base_dir` so its includes resolve, and the function to run as `entry`.
pub fn eval_source_entry_with_host(
    src: &str,
    base_dir: &Path,
    entry: &str,
    host: &mut dyn Host,
) -> Result<Value> {
    eval_source_with_options(src, base_dir, entry, &EvalOptions::default(), host)
}

/// How to evaluate a source.
#[derive(Debug, Clone)]
pub struct EvalOptions {
    /// The file it is from, for messages.
    pub file: String,
    /// Which contracts are checked, as in `EmitOptions`.
    pub contracts: Contracts,
}

impl Default for EvalOptions {
    fn default() -> Self {
        EvalOptions {
            file: "<eval>".to_string(),
            contracts: Contracts::default(),
        }
    }
}

/// `eval_source_entry_with_host`, with options.
pub fn eval_source_with_options(
    src: &str,
    base_dir: &Path,
    entry: &str,
    options: &EvalOptions,
    host: &mut dyn Host,
) -> Result<Value> {
    let ctx = CompileContext::new(src.to_string(), options.file.clone());
    let mut visited = HashSet::new();
    let (mut prog, mut signatures) = analyze(src, base_dir, &mut visited, &ctx)?;
    add_contract_checks(&mut prog, &mut signatures, options.contracts)?;
    eval_program(&prog, entry, host)
}

/// Evaluate a single REPL expression against accumulated value bindings and
/// function definitions — the eval dual of `compile_repl_expr_pack`. Bindings are
/// inlined as literals; functions are in scope; the expression is type-checked and
/// then evaluated. Returns the resulting `Value` and its inferred `Type` (the REPL
/// needs the type to render/store the result). This is the typed evaluation
/// primitive the REPL runs on (replacing the Wisp interpreter's dynamic eval).
pub fn eval_repl_expr(
    expr_source: &str,
    bindings: &HashMap<String, InlineValue>,
    functions: &[Function],
) -> Result<(Value, Type)> {
    eval_repl_expr_with_host(expr_source, bindings, functions, &[], &mut NullHost)
}

/// Like `eval_repl_expr`, but the expression may call `imports`, and those calls
/// dispatch to `host`. This is the seam that lets a REPL *session* reach a live
/// runtime (the Theater REPL) while staying the same interpreter the local REPL
/// runs on — the imports and host are the only difference. Import signatures join
/// the function signatures for parse + type-check, and the imports go into the
/// evaluated program so eval routes their calls to `host`.
pub fn eval_repl_expr_with_host(
    expr_source: &str,
    bindings: &HashMap<String, InlineValue>,
    functions: &[Function],
    imports: &[Import],
    host: &mut dyn Host,
) -> Result<(Value, Type)> {
    let tokens = tokenize(expr_source);
    if tokens.is_empty() {
        bail!("empty expression");
    }
    let ctx = CompileContext::new(expr_source.to_string(), "<repl>".to_string());
    let (sexpr, _) = parse_sexpr(&tokens, 0).map_err(|e| ctx.located(e))?;
    eval_repl_sexpr(&sexpr, expr_source, bindings, functions, imports, host)
}

/// The `SExpr`-level core of REPL evaluation, shared by `eval_repl_expr_with_host`
/// and `ReplSession` (which already holds parsed forms, so it skips re-tokenizing).
/// Inlines `bindings`, brings `functions` + `imports` into scope, infers the
/// expression's type, type-checks, and evaluates — import calls dispatch to `host`.
/// `source` is the original text the `SExpr`'s spans point into, for diagnostics.
pub(crate) fn eval_repl_sexpr(
    sexpr: &SExpr,
    source: &str,
    bindings: &HashMap<String, InlineValue>,
    functions: &[Function],
    imports: &[Import],
    host: &mut dyn Host,
) -> Result<(Value, Type)> {
    let ctx = CompileContext::new(source.to_string(), "<repl>".to_string());
    let inlined = inline_bindings(sexpr, bindings);

    let mut signatures: HashMap<String, Signature> = HashMap::new();
    for func in functions {
        signatures.insert(
            func.name.clone(),
            Signature {
                params: func.params.iter().map(|p| p.ty.clone()).collect(),
                result: func.return_type.clone(),
            },
        );
    }
    for import in imports {
        signatures.insert(
            import.name.clone(),
            Signature {
                params: import.params.iter().map(|p| p.ty.clone()).collect(),
                result: import.return_type.clone(),
            },
        );
    }
    let expr = parse_expr(
        &inlined,
        &[],
        &signatures,
        &HashMap::new(),
        &HashMap::new(),
        &ctx,
    )?;
    let return_type = check_expr(
        &expr,
        &HashMap::new(),
        &signatures,
        &HashMap::new(),
        &HashMap::new(),
        &HashMap::new(),
    )
    .map_err(|e| ctx.located_if_known(e))?;
    let eval_fn = Function {
        name: "eval".to_string(),
        params: vec![],
        return_type: return_type.clone(),
        contract: Contract::default(),
        body: expr,
    };
    let mut all_functions = functions.to_vec();
    all_functions.push(eval_fn);
    let mut prog = Program {
        functions: all_functions,
        imports: imports.to_vec(),
        exports: vec![ExportDef::simple("eval".to_string())],
        globals: vec![],
        records: vec![],
        variants: vec![],
        resources: vec![],
        capabilities: HashSet::new(),
        world_config: None,
        data_segments: vec![],
    };
    let mut full_signatures = collect_signatures(&prog)?;
    type_check(&prog, &full_signatures, &ctx)?;
    prog.strip_locations();
    add_contract_checks(&mut prog, &mut full_signatures, Contracts::default())?;
    Ok((eval_program(&prog, "eval", host)?, return_type))
}

type Env = HashMap<String, Value>;

fn eval_expr<'a>(ctx: &EvalCtx<'a>, expr: &'a Expr, env: &Env) -> Result<Value> {
    {
        let mut d = ctx.depth.borrow_mut();
        *d += 1;
        if *d > MAX_DEPTH {
            bail!("evaluation recursion limit exceeded");
        }
    }
    let result = eval_inner(ctx, expr, env);
    *ctx.depth.borrow_mut() -= 1;
    result
}

/// Evaluate `expr`. What is in tail position is evaluated by going round again, not deeper,
/// so a loop runs in constant stack, as it does compiled.
fn eval_inner<'a>(ctx: &EvalCtx<'a>, expr: &'a Expr, env: &Env) -> Result<Value> {
    let mut expr = expr;
    let mut env = Cow::Borrowed(env);
    loop {
        match eval_step(ctx, expr, env)? {
            Step::Done(value) => return Ok(value),
            Step::Tail(next, next_env) => (expr, env) = (next, next_env),
        }
    }
}

enum Step<'a, 'e> {
    Done(Value),
    /// The value is this expression's, here.
    Tail(&'a Expr, Cow<'e, Env>),
}

fn eval_step<'a, 'e>(ctx: &EvalCtx<'a>, expr: &'a Expr, env: Cow<'e, Env>) -> Result<Step<'a, 'e>> {
    match expr {
        Expr::Let {
            name, value, body, ..
        } => {
            let v = eval_expr(ctx, value, &env)?;
            let mut inner = env.into_owned();
            inner.insert(name.clone(), v);
            Ok(Step::Tail(body, Cow::Owned(inner)))
        }
        Expr::Begin { exprs } => {
            let Some((last, first)) = exprs.split_last() else {
                return Ok(Step::Done(Value::Unit));
            };
            for e in first {
                eval_expr(ctx, e, &env)?;
            }
            Ok(Step::Tail(last, env))
        }
        Expr::If {
            cond,
            then_branch,
            else_branch,
        } => {
            let holds = as_int(&eval_expr(ctx, cond, &env)?)? != 0;
            let next = if holds { then_branch } else { else_branch };
            Ok(Step::Tail(next, env))
        }
        Expr::Match { expr, cases } => {
            let scrut = eval_expr(ctx, expr, &env)?;
            let (arm, payload) = matching_arm(scrut, cases)?;
            let mut inner = env.into_owned();
            inner.extend(arm.bindings.iter().cloned().zip(payload));
            Ok(Step::Tail(&arm.body, Cow::Owned(inner)))
        }
        // Capabilities are static witnesses at runtime: an i32 that carries no data.
        Expr::WithCap { name, body, .. } => {
            let mut inner = env.into_owned();
            inner.insert(name.clone(), Value::Int(0));
            Ok(Step::Tail(body, Cow::Owned(inner)))
        }
        Expr::Call { name, args } if ctx.funcs.contains_key(name.as_str()) => {
            let func = ctx.funcs[name.as_str()];
            let argv = eval_args(ctx, args, &env)?;
            let params = func.params.iter().map(|p| p.name.clone());
            Ok(Step::Tail(
                &func.body,
                Cow::Owned(params.zip(argv).collect()),
            ))
        }
        _ => eval_value(ctx, expr, &env).map(Step::Done),
    }
}

/// Evaluate an expression with nothing in tail position.
fn eval_value<'a>(ctx: &EvalCtx<'a>, expr: &'a Expr, env: &Env) -> Result<Value> {
    match expr {
        Expr::Let { .. }
        | Expr::Begin { .. }
        | Expr::If { .. }
        | Expr::Match { .. }
        | Expr::WithCap { .. } => unreachable!("eval_step's"),
        Expr::Internal { op, args } => {
            let arg = args.first().map(|e| eval_expr(ctx, e, env)).transpose()?;
            match (op, arg) {
                (Internal::Fail(message), _) => bail!("{message}"),
                (Internal::TupleField(i), Some(Value::Tuple(mut fields))) if *i < fields.len() => {
                    Ok(fields.swap_remove(*i))
                }
                (Internal::Retype(_), Some(value)) => Ok(value),
                (Internal::Unit, _) => Ok(Value::Unit),
                (op, arg) => bail!("eval: {op:?} of {arg:?}"),
            }
        }
        Expr::Contract { .. } => contract_only(),
        Expr::At { .. } => unreachable!("strip_locations ran before eval"),
        Expr::Int { value, ty } => Ok(Value::from_int(*value, ty)),
        Expr::Float { value, .. } => Ok(Value::Float(*value)),
        Expr::StringLiteral(s) => Ok(Value::Str(s.clone())),
        Expr::Var(name) => env
            .get(name)
            .cloned()
            .ok_or_else(|| anyhow!("eval: unbound variable '{}'", name)),
        Expr::Ascribe { expr, ty } => {
            let v = eval_expr(ctx, expr, env)?;
            Ok(coerce(v, ty))
        }
        Expr::Call { name, args } => {
            let argv = eval_args(ctx, args, env)?;
            if let Some(import) = ctx.imports.get(name.as_str()) {
                // A call to an imported function is a host call — dispatch to the host.
                let v = ctx
                    .host
                    .borrow_mut()
                    .call(&import.module, &import.name, &argv)?;
                // A host may answer any integer type with an `Int`.
                Ok(match v {
                    Value::Int(n) => Value::from_int(n, &import.return_type),
                    v => v,
                })
            } else {
                bail!("eval: call to unknown function '{}'", name)
            }
        }
        Expr::WasmInstr { name, args } => {
            let argv = eval_args(ctx, args, env)?;
            eval_wasm_instr(name, &argv)
        }
        Expr::GlobalGet { name } => ctx
            .globals
            .borrow()
            .get(name)
            .cloned()
            .ok_or_else(|| anyhow!("eval: unknown global '{}'", name)),
        Expr::GlobalSet { name, value } => {
            let v = eval_expr(ctx, value, env)?;
            ctx.globals.borrow_mut().insert(name.clone(), v);
            Ok(Value::Unit)
        }
        Expr::RecordConstruct {
            record_name,
            fields,
        } => Ok(Value::Record {
            name: record_name.clone(),
            fields: eval_args(ctx, fields, env)?,
        }),
        Expr::RecordAccess {
            record_name,
            field_name,
            expr,
        } => {
            let v = eval_expr(ctx, expr, env)?;
            let Value::Record { fields, .. } = v else {
                bail!("eval: field access on non-record");
            };
            let def = ctx
                .records
                .get(record_name.as_str())
                .ok_or_else(|| anyhow!("eval: unknown record '{}'", record_name))?;
            let idx = def
                .fields
                .iter()
                .position(|fd| fd.name == *field_name)
                .ok_or_else(|| {
                    anyhow!(
                        "eval: record '{}' has no field '{}'",
                        record_name,
                        field_name
                    )
                })?;
            Ok(fields[idx].clone())
        }
        Expr::VariantConstruct {
            case_name, payload, ..
        } => Ok(Value::Variant {
            case: case_name.clone(),
            payload: eval_args(ctx, payload, env)?,
        }),
        Expr::Some { value, .. } => Ok(Value::Opt(Some(Box::new(eval_expr(ctx, value, env)?)))),
        Expr::None { .. } => Ok(Value::Opt(None)),
        Expr::Ok { value, .. } => Ok(Value::Res(Ok(Box::new(eval_expr(ctx, value, env)?)))),
        Expr::Err { value, .. } => Ok(Value::Res(Err(Box::new(eval_expr(ctx, value, env)?)))),
        Expr::ListNew { .. } => Ok(Value::List(Vec::new())),
        Expr::ListPush { list, value } => {
            let mut v = as_list(eval_expr(ctx, list, env)?)?;
            v.push(eval_expr(ctx, value, env)?);
            Ok(Value::List(v))
        }
        Expr::ListGet { list, index } => {
            let v = as_list(eval_expr(ctx, list, env)?)?;
            let i = as_int(&eval_expr(ctx, index, env)?)? as usize;
            v.get(i)
                .cloned()
                .ok_or_else(|| anyhow!("eval: list index {} out of bounds", i))
        }
        // The tree-walker's lists are values, so there is nothing to share a write.
        Expr::ListSetInPlace { .. }
        | Expr::ListPushInPlace { .. }
        | Expr::ListTruncateInPlace { .. } => {
            bail!(
                "eval: in-place list writes (list-set!, list-push!, list-truncate!) need the compiled back-end"
            )
        }
        Expr::ListLen { list } => Ok(Value::Int(as_list(eval_expr(ctx, list, env)?)?.len() as i64)),
        Expr::StringLen { string } => Ok(Value::Int(
            as_str(eval_expr(ctx, string, env)?)?.len() as i64
        )),
        Expr::StringRef { string, index } => {
            let s = as_str(eval_expr(ctx, string, env)?)?;
            let i = as_int(&eval_expr(ctx, index, env)?)? as usize;
            s.as_bytes()
                .get(i)
                .map(|b| Value::Int(*b as i64))
                .ok_or_else(|| anyhow!("eval: string index {} out of bounds", i))
        }
        Expr::Substring { string, start, end } => {
            let s = as_str(eval_expr(ctx, string, env)?)?;
            let a = as_int(&eval_expr(ctx, start, env)?)? as usize;
            let b = as_int(&eval_expr(ctx, end, env)?)? as usize;
            let bytes = s.as_bytes();
            if a > b || b > bytes.len() {
                bail!("eval: substring bounds out of range");
            }
            Ok(Value::Str(
                String::from_utf8_lossy(&bytes[a..b]).into_owned(),
            ))
        }
        Expr::StringAppend { left, right } => {
            let mut s = as_str(eval_expr(ctx, left, env)?)?;
            s.push_str(&as_str(eval_expr(ctx, right, env)?)?);
            Ok(Value::Str(s))
        }
        Expr::StringEq { left, right } => {
            let a = as_str(eval_expr(ctx, left, env)?)?;
            let b = as_str(eval_expr(ctx, right, env)?)?;
            Ok(Value::Int((a == b) as i64))
        }
        Expr::TupleConstruct { values } => Ok(Value::Tuple(eval_args(ctx, values, env)?)),
        Expr::ReleaseCap { value } => {
            eval_expr(ctx, value, env)?;
            Ok(Value::Int(0))
        }
        Expr::BorrowCap { name } => env
            .get(name)
            .cloned()
            .ok_or_else(|| anyhow!("eval: borrow of unbound capability '{}'", name)),
        // Raw-memory / `any` / host operations are codegen-only.
        Expr::HeapAlloc { .. }
        | Expr::HeapFree { .. }
        | Expr::HeapStats
        | Expr::AnyFromS32 { .. }
        | Expr::AnyToS32 { .. }
        | Expr::AnyFromString { .. }
        | Expr::AnyToString { .. }
        | Expr::AnyAddr { .. }
        | Expr::AnyFromAddr { .. }
        | Expr::StringAddr { .. }
        | Expr::StringFromAddr { .. }
        | Expr::StringFromBytes { .. }
        | Expr::StringToBytes { .. }
        | Expr::RawInvoke { .. } => {
            bail!(
                "eval: raw-memory / any / host operations are not supported by the tree-walking back-end"
            )
        }
    }
}

fn eval_args<'a>(ctx: &EvalCtx<'a>, args: &'a [Expr], env: &Env) -> Result<Vec<Value>> {
    args.iter().map(|a| eval_expr(ctx, a, env)).collect()
}

/// The arm that matches `scrut`, and the values it binds.
fn matching_arm(scrut: Value, cases: &[MatchArm]) -> Result<(&MatchArm, Vec<Value>)> {
    let (case, payload) = case_of(&scrut)?;
    // The first named arm that matches, else a `_` wildcard arm.
    for arm in cases.iter().filter(|a| a.case_name == case) {
        if parts_match(&arm.parts, &payload)? {
            let mut found = Vec::new();
            bind_parts(&arm.parts, scrut, &mut found);
            return Ok((arm, found));
        }
    }
    let wild = cases.iter().find(|a| a.is_wildcard());
    let arm = wild.ok_or_else(|| anyhow!("eval: no match arm for case '{}'", case))?;
    Ok((arm, Vec::new()))
}

/// The case a value is, as a pattern names it, and what is in it.
fn case_of(value: &Value) -> Result<(&str, Vec<&Value>)> {
    Ok(match value {
        Value::Variant { case, payload } => (case, payload.iter().collect()),
        Value::Record { name, fields } => (name, fields.iter().collect()),
        Value::Opt(Some(v)) => ("some", vec![&**v]),
        Value::Opt(None) => ("none", vec![]),
        Value::Res(Ok(v)) => ("ok", vec![&**v]),
        Value::Res(Err(v)) => ("err", vec![&**v]),
        other => bail!("eval: match on non-variant value {:?}", other),
    })
}

/// Whether `values` match the parts of a pattern.
fn parts_match(parts: &[MatchPattern], values: &[&Value]) -> Result<bool> {
    for (part, value) in parts.iter().zip(values) {
        if let MatchPattern::Case { name, parts } = part {
            let (case, payload) = case_of(value)?;
            if case != name || !parts_match(parts, &payload)? {
                return Ok(false);
            }
        }
    }
    Ok(true)
}

/// What the names in the parts of a pattern bind in `value`, which matches it.
fn bind_parts(parts: &[MatchPattern], value: Value, out: &mut Vec<Value>) {
    let values = match value {
        Value::Variant { payload, .. } => payload,
        Value::Record { fields, .. } => fields,
        Value::Opt(v) => v.into_iter().map(|v| *v).collect(),
        Value::Res(Ok(v) | Err(v)) => vec![*v],
        _ => Vec::new(),
    };
    for (part, value) in parts.iter().zip(values) {
        match part {
            MatchPattern::Name(_) => out.push(value),
            MatchPattern::Case { parts, .. } => bind_parts(parts, value, out),
        }
    }
}

fn as_int(v: &Value) -> Result<i64> {
    v.int_bits()
        .ok_or_else(|| anyhow!("eval: expected an integer, got {:?}", v))
}

fn as_float(v: &Value) -> Result<f64> {
    match v {
        Value::Float(x) => Ok(*x),
        other => bail!("eval: expected a float, got {:?}", other),
    }
}

fn as_list(v: Value) -> Result<Vec<Value>> {
    match v {
        Value::List(xs) => Ok(xs),
        other => bail!("eval: expected a list, got {:?}", other),
    }
}

fn as_str(v: Value) -> Result<String> {
    match v {
        Value::Str(s) => Ok(s),
        other => bail!("eval: expected a string, got {:?}", other),
    }
}

/// Numeric cast/ascription on a value (mirrors `conversion_instr`'s intent).
fn coerce(v: Value, to: &Type) -> Value {
    let n = match (&v, to) {
        (Value::Float(x), Type::F32) => return Value::Float(*x as f32 as f64),
        (Value::Float(_), Type::F64) => return v,
        (Value::Float(x), Type::S32 | Type::S64) => return Value::Int(*x as i64),
        (Value::Float(x), Type::U64) => return Value::U64(*x as u64),
        (Value::Float(x), Type::Bool) => return Value::Bool(*x != 0.0),
        (Value::Float(x), _) => *x as i64,
        (Value::U64(n), Type::F32 | Type::F64) => return Value::Float(*n as f64),
        _ => match v.int_bits() {
            Some(n) => n,
            None => return v,
        },
    };
    match to {
        Type::F32 | Type::F64 => Value::Float(n as f64),
        Type::S32 => Value::Int(n as i32 as i64),
        Type::U8 => Value::Int(n & 0xFF),
        Type::U16 => Value::Int(n & 0xFFFF),
        _ => Value::from_int(n, to),
    }
}

/// Evaluate a wasm instruction over already-evaluated operands.
fn eval_wasm_instr(name: &str, args: &[Value]) -> Result<Value> {
    // `*.const` carries its value as the single operand.
    if let Some(rest) = name.strip_suffix(".const") {
        return match rest {
            "i32" | "i64" => Ok(Value::Int(as_int(&args[0])?)),
            "f32" | "f64" => Ok(args[0].clone()),
            _ => bail!("eval: unknown const '{}'", name),
        };
    }
    // Unary.
    match name {
        "i32.eqz" | "i64.eqz" => return Ok(Value::Int((as_int(&args[0])? == 0) as i64)),
        "i64.extend_i32_s" => return Ok(Value::Int(as_int(&args[0])? as i32 as i64)),
        "i64.extend_i32_u" => return Ok(Value::Int((as_int(&args[0])? as i32 as u32) as i64)),
        "i32.wrap_i64" => return Ok(Value::Int(as_int(&args[0])? as i32 as i64)),
        "f64.promote_f32" | "f32.demote_f64" => return Ok(Value::Float(as_float(&args[0])?)),
        "f32.convert_i32_s" | "f64.convert_i32_s" | "f32.convert_i64_s" | "f64.convert_i64_s" => {
            return Ok(Value::Float(as_int(&args[0])? as f64));
        }
        "i32.trunc_f32_s" | "i32.trunc_f64_s" | "i64.trunc_f32_s" | "i64.trunc_f64_s" => {
            return Ok(Value::Int(as_float(&args[0])? as i64));
        }
        _ => {}
    }
    // Binary: dispatch float vs integer, 32- vs 64-bit, by the instruction name.
    let (is_i64, is_float) = (name.starts_with("i64."), name.starts_with('f'));
    if is_float {
        let (a, b) = (as_float(&args[0])?, as_float(&args[1])?);
        let op = name.split_once('.').map(|(_, o)| o).unwrap_or("");
        return Ok(match op {
            "add" => Value::Float(a + b),
            "sub" => Value::Float(a - b),
            "mul" => Value::Float(a * b),
            "div" => Value::Float(a / b),
            "eq" => Value::Int((a == b) as i64),
            "ne" => Value::Int((a != b) as i64),
            "lt" => Value::Int((a < b) as i64),
            "le" => Value::Int((a <= b) as i64),
            "gt" => Value::Int((a > b) as i64),
            "ge" => Value::Int((a >= b) as i64),
            _ => bail!("eval: unsupported float instruction '{}'", name),
        });
    }
    let (a, b) = (as_int(&args[0])?, as_int(&args[1])?);
    let op = name.split_once('.').map(|(_, o)| o).unwrap_or("");
    if matches!(op, "div_s" | "div_u") && b == 0 {
        bail!("eval: division by zero");
    }
    if matches!(op, "rem_s" | "rem_u") && b == 0 {
        bail!("eval: remainder by zero");
    }
    // Compute at the instruction's own width.
    macro_rules! integer_op {
        ($s:ty, $u:ty) => {{
            let (a, b) = (a as $s, b as $s);
            let (ua, ub) = (a as $u, b as $u);
            let r: $s = match op {
                "add" => a.wrapping_add(b),
                "sub" => a.wrapping_sub(b),
                "mul" => a.wrapping_mul(b),
                "div_s" => a.wrapping_div(b),
                "rem_s" => a.wrapping_rem(b),
                "div_u" => (ua / ub) as $s,
                "rem_u" => (ua % ub) as $s,
                "and" => a & b,
                "or" => a | b,
                "xor" => a ^ b,
                "shl" => a.wrapping_shl(b as u32),
                "shr_s" => a.wrapping_shr(b as u32),
                "shr_u" => ua.wrapping_shr(b as u32) as $s,
                "rotl" => a.rotate_left(b as u32 % <$s>::BITS),
                "rotr" => a.rotate_right(b as u32 % <$s>::BITS),
                "eq" => return Ok(Value::Int((a == b) as i64)),
                "ne" => return Ok(Value::Int((a != b) as i64)),
                "lt_s" => return Ok(Value::Int((a < b) as i64)),
                "le_s" => return Ok(Value::Int((a <= b) as i64)),
                "gt_s" => return Ok(Value::Int((a > b) as i64)),
                "ge_s" => return Ok(Value::Int((a >= b) as i64)),
                "lt_u" => return Ok(Value::Int((ua < ub) as i64)),
                "le_u" => return Ok(Value::Int((ua <= ub) as i64)),
                "gt_u" => return Ok(Value::Int((ua > ub) as i64)),
                "ge_u" => return Ok(Value::Int((ua >= ub) as i64)),
                _ => bail!("eval: unsupported integer instruction '{}'", name),
            };
            r as i64
        }};
    }
    let r = if is_i64 {
        integer_op!(i64, u64)
    } else {
        integer_op!(i32, u32)
    };
    // Unsigned operands give an unsigned result (`lookup_wasm_instr_for`).
    Ok(match &args[0] {
        Value::U32(_) => Value::U32(r as u32),
        Value::U64(_) => Value::U64(r as u64),
        _ => Value::Int(r),
    })
}
