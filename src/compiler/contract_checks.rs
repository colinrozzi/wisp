use super::*;
use std::str::FromStr;

// Checking contracts at run time (docs/proposals/VERIFICATION.md §2.5). `add_contract_checks`
// runs on the type-checked `Program`, before either back-end, and writes each contract into
// its function as ordinary code. So the back-ends check the same things, and know nothing of
// contracts but `Internal`, the few operations source code has no way to write.
//
// A function's `requires` go before its body, which leaves the body's tail calls alone. Its
// `ensures` have to run after it, so they can't: a loop would hold a frame per step. So a
// function with `ensures` is split in two:
//
//     (fn f (params) ret          (let (r (f~inner params)) (begin ENSURES r)))
//     (fn f~inner (params) ret    (begin REQUIRES body))
//
// and a call to `f` from a function that `f` itself can reach, a recursive one, goes to
// `f~inner`: `ensures` is checked where the recursion is entered. The calls contracts make
// count too, so that a contract may use its own function without checking itself forever.
//
// What contracts have and code hasn't:
//   - `==` is a function per type (`same`), and a quantifier is a loop, a function over the
//     variables its condition uses (`quantifier`).
//   - An `int` is an s64 where its range, known from the types it comes from, shows it fits,
//     and else a list of limbs (contract_int.wisp). Its value is always exact.

/// Which contracts are checked at run time: `--contracts`, or `GRANITE_CONTRACTS`, which
/// overrides it for every compile and eval.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Default)]
pub enum Contracts {
    Off,
    /// `requires` only.
    #[default]
    Requires,
    /// `requires` and `ensures`.
    All,
}

impl FromStr for Contracts {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, String> {
        match s {
            "off" => Ok(Contracts::Off),
            "requires" => Ok(Contracts::Requires),
            "all" => Ok(Contracts::All),
            _ => Err(format!("'{s}' is not off, requires or all")),
        }
    }
}

/// What the code written for a contract does that source code can't (`Expr::Internal`).
#[derive(Debug, Clone, PartialEq)]
pub enum Internal {
    /// Stop, saying this: a trap in a function of this name, or `eval`'s error. An s32, for
    /// a place that has a value.
    Fail(String),
    /// The field of a tuple.
    TupleField(usize),
    /// The same bits as this type: a handle as its s32, an `any` as a string of its bytes.
    Retype(Type),
    /// The unit value.
    Unit,
}

impl Internal {
    /// The type it gives, `arg` being its operand's.
    pub(crate) fn result_type(&self, arg: Option<Type>) -> Result<Type> {
        Ok(match (self, arg) {
            (Internal::Fail(_), _) => Type::S32,
            (Internal::Unit, _) => Type::Tuple(vec![]),
            (Internal::Retype(ty), _) => ty.clone(),
            (Internal::TupleField(i), Some(Type::Tuple(fields))) if *i < fields.len() => {
                fields[*i].clone()
            }
            (Internal::TupleField(i), ty) => bail!("no field {i} in {ty:?}"),
        })
    }
}

/// Starts the words of every failure, by which `granite run` knows one.
pub const CONTRACT_FAILED: &str = "contract failed: ";

/// Write the checks `level` asks for into `prog`, whose contracts are then gone.
pub(crate) fn add_contract_checks(
    prog: &mut Program,
    signatures: &mut HashMap<String, Signature>,
    level: Contracts,
) -> Result<()> {
    let level = match std::env::var("GRANITE_CONTRACTS") {
        Ok(v) if !v.is_empty() => v.parse().map_err(|e| anyhow!("GRANITE_CONTRACTS: {e}"))?,
        _ => level,
    };
    let mut contracts: Vec<Contract> = prog
        .functions
        .iter_mut()
        .map(|f| std::mem::take(&mut f.contract))
        .collect();
    for contract in &mut contracts {
        if level < Contracts::Requires {
            contract.requires.clear();
        }
        if level < Contracts::All {
            contract.ensures.clear();
        }
        for condition in contract.requires.iter_mut().chain(&mut contract.ensures) {
            condition.expr.strip_locations();
        }
    }
    if contracts
        .iter()
        .all(|c| c.requires.is_empty() && c.ensures.is_empty())
    {
        return Ok(());
    }

    let calls = Calls::of(&prog.functions, &contracts);
    let mut inner_names = HashMap::new();
    for (func, contract) in prog.functions.iter().zip(&contracts) {
        let checks_itself = calls.reach_through(&contract.requires, &func.name);
        if !contract.ensures.is_empty() || checks_itself {
            let mut inner = format!("{}~inner", func.name);
            while signatures.contains_key(&inner) {
                inner.push('~');
            }
            signatures.insert(inner.clone(), signatures[&func.name].clone());
            inner_names.insert(func.name.clone(), (inner, checks_itself));
        }
    }

    let functions = std::mem::take(&mut prog.functions);
    let mut writer = Writer {
        signatures,
        globals: prog
            .globals
            .iter()
            .map(|g| (g.name.clone(), (g.ty.clone(), g.mutable)))
            .collect(),
        records: prog
            .records
            .iter()
            .map(|r| (r.name.clone(), r.clone()))
            .collect(),
        variants: prog
            .variants
            .iter()
            .map(|v| (v.name.clone(), v.clone()))
            .collect(),
        functions: Vec::new(),
        sames: Vec::new(),
        names: 0,
        wide: false,
    };
    for (mut func, mut contract) in functions.into_iter().zip(contracts) {
        let caller = func.name.clone();
        let conditions = contract.requires.iter_mut().chain(&mut contract.ensures);
        for e in conditions.map(|c| &mut c.expr).chain([&mut func.body]) {
            // A call within a recursion goes past the checks made on entering it.
            rename_calls(e, &|callee| {
                let (inner, _) = inner_names.get(callee)?;
                calls.reaches(callee, &caller).then(|| inner.clone())
            });
        }
        writer.function(func, &contract, inner_names.get(&caller))?;
    }
    prog.functions = std::mem::take(&mut writer.functions);
    if writer.wide {
        let source = include_str!("contract_int.wisp");
        let ctx = CompileContext::new(source.to_string(), "contract_int.wisp".to_string());
        let (ints, int_signatures) = analyze(source, Path::new("."), &mut HashSet::new(), &ctx)?;
        for name in int_signatures.keys() {
            if signatures.contains_key(name) {
                bail!("'{name}' is a name contracts use: rename the function");
            }
        }
        prog.functions.extend(ints.functions);
        signatures.extend(int_signatures);
    }
    Ok(())
}

fn rename_calls(e: &mut Expr, new_name: &dyn Fn(&str) -> Option<String>) {
    if let Expr::Call { name, .. } = e
        && let Some(new) = new_name(name)
    {
        *name = new;
    }
    for child in expr_children_mut(e) {
        rename_calls(child, new_name);
    }
}

/// What each function can end up calling, in its body or its contract.
struct Calls(HashMap<String, HashSet<String>>);

impl Calls {
    fn of(functions: &[Function], contracts: &[Contract]) -> Calls {
        let mut calls = HashMap::new();
        for (func, contract) in functions.iter().zip(contracts) {
            let mut called = HashSet::new();
            collect_called(&func.body, &mut called);
            for condition in contract.requires.iter().chain(&contract.ensures) {
                collect_called(&condition.expr, &mut called);
            }
            let called = called.into_iter().map(str::to_string).collect();
            calls.insert(func.name.clone(), called);
        }
        Calls(calls)
    }

    /// Whether `from` is `to`, or calls it, or calls what does.
    fn reaches(&self, from: &str, to: &str) -> bool {
        let mut seen = HashSet::from([from]);
        let mut left = vec![from];
        while let Some(name) = left.pop() {
            if name == to {
                return true;
            }
            for next in self.0.get(name).into_iter().flatten() {
                if seen.insert(next) {
                    left.push(next);
                }
            }
        }
        false
    }

    fn reach_through(&self, conditions: &[Condition], to: &str) -> bool {
        let mut called = HashSet::new();
        for condition in conditions {
            collect_called(&condition.expr, &mut called);
        }
        called.into_iter().any(|name| self.reaches(name, to))
    }
}

/// The values an integer may have. Beyond an i128 it saturates, which is wide anyway.
#[derive(Clone, Copy, Debug)]
struct Range {
    low: i128,
    high: i128,
}

impl Range {
    fn new(low: i128, high: i128) -> Range {
        Range { low, high }
    }

    fn of(ty: &Type) -> Range {
        match ty {
            Type::U8 => Range::new(0, u8::MAX.into()),
            Type::U16 => Range::new(0, u16::MAX.into()),
            Type::U32 => Range::new(0, u32::MAX.into()),
            Type::U64 => Range::new(0, u64::MAX.into()),
            Type::S64 => Range::new(i64::MIN.into(), i64::MAX.into()),
            _ => Range::new(i32::MIN.into(), i32::MAX.into()),
        }
    }

    fn within(self, ty: &Type) -> bool {
        let all = Range::of(ty);
        all.low <= self.low && self.high <= all.high
    }

    fn join(self, other: Range) -> Range {
        Range::new(self.low.min(other.low), self.high.max(other.high))
    }

    fn combine(self, op: &ContractOp, other: Range) -> Range {
        match op {
            ContractOp::Add => Range::new(
                self.low.saturating_add(other.low),
                self.high.saturating_add(other.high),
            ),
            ContractOp::Sub => Range::new(
                self.low.saturating_sub(other.high),
                self.high.saturating_sub(other.low),
            ),
            _ => {
                let corners = [
                    self.low.saturating_mul(other.low),
                    self.low.saturating_mul(other.high),
                    self.high.saturating_mul(other.low),
                    self.high.saturating_mul(other.high),
                ];
                Range::new(
                    corners.into_iter().min().expect("four corners"),
                    corners.into_iter().max().expect("four corners"),
                )
            }
        }
    }
}

/// An `int`: an s64, or when `wide` a list of limbs.
struct Int {
    expr: Expr,
    range: Range,
    wide: bool,
}

/// How an `int` is held.
#[derive(Clone, Copy, Debug)]
struct Held {
    range: Range,
    wide: bool,
}

/// A variable in a condition: its type there, and for an `int`, how it is held.
#[derive(Clone)]
struct Variable {
    ty: Type,
    held: Option<Held>,
}

impl Variable {
    fn code_type(&self) -> Type {
        match self.held {
            Some(Held { wide: false, .. }) => Type::S64,
            _ => code_type(&self.ty),
        }
    }
}

/// The type code has for a contract's `ty`: an `int` inside a tuple is always limbs.
fn code_type(ty: &Type) -> Type {
    match ty {
        Type::Int => limbs(),
        Type::Tuple(fields) => Type::Tuple(fields.iter().map(code_type).collect()),
        _ => ty.clone(),
    }
}

fn limbs() -> Type {
    Type::List(Box::new(Type::S64))
}

type Scope = HashMap<String, Variable>;

/// A lowered expression: its type in the contract, and for an `int`, how it is held.
struct Lowered {
    expr: Expr,
    ty: Type,
    held: Option<Held>,
}

impl Lowered {
    fn new(expr: Expr, ty: Type) -> Lowered {
        Lowered {
            expr,
            ty,
            held: None,
        }
    }

    fn int(n: Int) -> Lowered {
        Lowered {
            expr: n.expr,
            ty: Type::Int,
            held: Some(Held {
                range: n.range,
                wide: n.wide,
            }),
        }
    }

    fn bool(condition: Expr) -> Lowered {
        Lowered::new(ascribe(condition, Type::Bool), Type::Bool)
    }

    fn variable(&self) -> Variable {
        Variable {
            ty: self.ty.clone(),
            held: self.held,
        }
    }
}

fn s32(value: i64) -> Expr {
    Expr::Int {
        value,
        ty: Type::S32,
    }
}

fn var(name: &str) -> Expr {
    Expr::Var(name.to_string())
}

fn ascribe(expr: Expr, ty: Type) -> Expr {
    Expr::Ascribe {
        expr: Box::new(expr),
        ty,
    }
}

fn instr(name: &str, args: Vec<Expr>) -> Expr {
    Expr::WasmInstr {
        name: name.to_string(),
        args,
    }
}

fn call(name: &str, args: Vec<Expr>) -> Expr {
    Expr::Call {
        name: name.to_string(),
        args,
    }
}

fn branch(cond: Expr, then_branch: Expr, else_branch: Expr) -> Expr {
    Expr::If {
        cond: Box::new(cond),
        then_branch: Box::new(then_branch),
        else_branch: Box::new(else_branch),
    }
}

fn bind(name: &str, value: Expr, body: Expr) -> Expr {
    Expr::Let {
        name: name.to_string(),
        value: Box::new(value),
        body: Box::new(body),
        mult: Multiplicity::Un,
    }
}

fn arm(case_name: &str, bindings: Vec<String>, body: Expr) -> MatchArm {
    MatchArm {
        case_name: case_name.to_string(),
        binding_mult: vec![Multiplicity::Un; bindings.len()],
        parts: bindings.iter().cloned().map(MatchPattern::Name).collect(),
        bindings,
        body,
    }
}

fn internal(op: Internal, arg: Expr) -> Expr {
    Expr::Internal {
        op,
        args: vec![arg],
    }
}

struct Writer<'a> {
    signatures: &'a mut HashMap<String, Signature>,
    globals: HashMap<String, (Type, bool)>,
    records: HashMap<String, RecordDef>,
    variants: HashMap<String, VariantDef>,
    /// The program's functions, and those written for its contracts.
    functions: Vec<Function>,
    /// The function that compares two values of each type.
    sames: Vec<(Type, String)>,
    /// How many names were made up.
    names: usize,
    /// Whether contract_int.wisp is needed.
    wide: bool,
}

impl Writer<'_> {
    /// Add `func` with its checks, in two parts if it has an inner name; the flag says that
    /// its `requires` are checked in the outer one.
    fn function(
        &mut self,
        mut func: Function,
        contract: &Contract,
        inner: Option<&(String, bool)>,
    ) -> Result<()> {
        let mut scope: Scope = func
            .params
            .iter()
            .map(|p| {
                let ty = p.ty.clone();
                (p.name.clone(), Variable { ty, held: None })
            })
            .collect();
        let requires = self.checks("requires", &contract.requires, &func.name, &scope)?;
        let checked = |mut checks: Vec<Expr>, body: Expr| {
            if checks.is_empty() {
                return body;
            }
            checks.push(body);
            Expr::Begin { exprs: checks }
        };
        let Some((inner, requires_outside)) = inner else {
            func.body = checked(requires, func.body);
            self.functions.push(func);
            return Ok(());
        };

        let args = func.params.iter().map(|p| var(&p.name)).collect();
        let enter = call(inner, args);
        let outer = if contract.ensures.is_empty() {
            enter
        } else {
            let result = contract.result.as_ref().expect("ensures names the result");
            let ty = func.return_type.clone();
            let unit = is_unit_type(&ty);
            scope.insert(result.clone(), Variable { ty, held: None });
            let ensures = self.checks("ensures", &contract.ensures, &func.name, &scope)?;
            if unit {
                // There is nothing to hold it in.
                let mut all = vec![enter];
                all.extend(ensures);
                let unit = Expr::Internal {
                    op: Internal::Unit,
                    args: vec![],
                };
                checked(all, unit)
            } else {
                bind(result, enter, checked(ensures, var(result)))
            }
        };
        let (before, within) = if *requires_outside {
            (requires, vec![])
        } else {
            (vec![], requires)
        };
        self.functions.push(Function {
            name: inner.clone(),
            params: func.params.clone(),
            return_type: func.return_type.clone(),
            contract: Contract::default(),
            body: checked(within, func.body),
        });
        func.body = checked(before, outer);
        self.functions.push(func);
        Ok(())
    }

    /// `(if condition 0 FAIL)` for each condition.
    fn checks(
        &mut self,
        clause: &str,
        conditions: &[Condition],
        function: &str,
        scope: &Scope,
    ) -> Result<Vec<Expr>> {
        conditions
            .iter()
            .map(|c| {
                let holds = self.lower(&c.expr, scope)?.expr;
                let fail = Expr::Internal {
                    op: Internal::Fail(format!(
                        "{CONTRACT_FAILED}{clause} {} of '{function}', at {}",
                        c.text, c.place
                    )),
                    args: vec![],
                };
                Ok(branch(holds, s32(0), fail))
            })
            .collect()
    }

    fn fresh(&mut self, what: &str) -> String {
        loop {
            self.names += 1;
            let name = format!("contract--{what}--{}", self.names);
            if !self.signatures.contains_key(&name) {
                return name;
            }
        }
    }

    /// Declare a function, for `define` to write.
    fn declare(&mut self, name: &str, params: &[(String, Type)], result: Type) {
        let params = params.iter().map(|(_, ty)| ty.clone()).collect();
        self.signatures
            .insert(name.to_string(), Signature { params, result });
    }

    fn define(&mut self, name: &str, params: Vec<(String, Type)>, body: Expr) {
        self.functions.push(Function {
            name: name.to_string(),
            params: params
                .into_iter()
                .map(|(name, ty)| Parameter {
                    name,
                    ty,
                    scopes: ScopeSet::base(),
                    mult: Multiplicity::Un,
                })
                .collect(),
            return_type: self.signatures[name].result.clone(),
            contract: Contract::default(),
            body,
        });
    }

    fn type_of(&self, e: &Expr, scope: &Scope) -> Result<Type> {
        let types = scope
            .iter()
            .map(|(name, v)| (name.clone(), v.ty.clone()))
            .collect();
        check_expr(
            e,
            &types,
            self.signatures,
            &self.globals,
            &self.records,
            &self.variants,
        )
    }

    /// Part of a condition as code.
    fn lower(&mut self, e: &Expr, scope: &Scope) -> Result<Lowered> {
        match e {
            Expr::Contract { op, args } => self.operator(op, args, scope),
            Expr::Var(name) if scope.contains_key(name) => {
                let Variable { ty, held } = scope[name].clone();
                let expr = e.clone();
                Ok(Lowered { expr, ty, held })
            }
            Expr::Let {
                name,
                value,
                body,
                mult,
            } => {
                let value = self.lower(value, scope)?;
                let mut inner = scope.clone();
                inner.insert(name.clone(), value.variable());
                let mut body = self.lower(body, &inner)?;
                body.expr = Expr::Let {
                    name: name.clone(),
                    value: Box::new(value.expr),
                    body: Box::new(body.expr),
                    mult: *mult,
                };
                Ok(body)
            }
            Expr::If {
                cond,
                then_branch,
                else_branch,
            } => {
                let cond = self.lower(cond, scope)?.expr;
                let mut branches = vec![
                    self.lower(then_branch, scope)?,
                    self.lower(else_branch, scope)?,
                ];
                let (ty, held) = self.join(&mut branches);
                let [then_branch, else_branch] = branches.try_into().ok().expect("two branches");
                Ok(Lowered {
                    expr: branch(cond, then_branch.expr, else_branch.expr),
                    ty,
                    held,
                })
            }
            Expr::Match { expr, cases } => {
                let matched = self.lower(expr, scope)?;
                let mut bodies = Vec::new();
                for case in cases {
                    let mut inner = scope.clone();
                    let bound = bound(case, &matched.ty, &self.records, &self.variants)?;
                    for (name, ty, _) in bound {
                        inner.insert(name, Variable { ty, held: None });
                    }
                    bodies.push(self.lower(&case.body, &inner)?);
                }
                let (ty, held) = self.join(&mut bodies);
                let cases = cases.iter().zip(bodies).map(|(case, body)| MatchArm {
                    body: body.expr,
                    ..case.clone()
                });
                Ok(Lowered {
                    expr: Expr::Match {
                        expr: Box::new(matched.expr),
                        cases: cases.collect(),
                    },
                    ty,
                    held,
                })
            }
            Expr::Ascribe { expr, ty } => {
                let value = self.lower(expr, scope)?;
                let expr = match value.held {
                    Some(Held { wide: true, .. }) => self.int_call("to-s64", vec![value.expr]),
                    _ => value.expr,
                };
                Ok(Lowered::new(ascribe(expr, ty.clone()), ty.clone()))
            }
            _ => {
                let ty = self.type_of(e, scope)?;
                let mut expr = e.clone();
                let in_tuple = matches!(e, Expr::TupleConstruct { .. });
                for child in expr_children_mut(&mut expr) {
                    let value = self.lower(child, scope)?;
                    // Only a tuple and an index take an int as it is.
                    *child = match value.held {
                        None => value.expr,
                        Some(_) if in_tuple => {
                            let n = self.int(value);
                            self.widened(n)
                        }
                        Some(_) => self.index(value),
                    };
                }
                Ok(Lowered::new(expr, ty))
            }
        }
    }

    /// An `int` as an s32 index.
    fn index(&mut self, value: Lowered) -> Expr {
        let n = self.int(value);
        if n.wide {
            self.int_call("wide-index", vec![n.expr])
        } else if n.range.within(&Type::S32) {
            instr("i32.wrap_i64", vec![n.expr])
        } else {
            self.int_call("index", vec![n.expr])
        }
    }

    /// Give the branches of an `if` or a `match` one type, held one way.
    fn join(&mut self, branches: &mut Vec<Lowered>) -> (Type, Option<Held>) {
        if branches.iter().all(|b| b.held.is_none()) {
            return (branches[0].ty.clone(), None);
        }
        let ints: Vec<Int> = branches.drain(..).map(|b| self.int(b)).collect();
        let range = ints.iter().map(|n| n.range).reduce(Range::join);
        let held = Held {
            range: range.expect("a branch"),
            wide: ints.iter().any(|n| n.wide),
        };
        for n in ints {
            let expr = if held.wide { self.widened(n) } else { n.expr };
            branches.push(Lowered::new(expr, Type::Int));
        }
        (Type::Int, Some(held))
    }

    /// What a case of `ty` holds; nothing for a wildcard.
    fn payload(&self, ty: &Type, case_name: &str) -> Vec<Type> {
        match (ty, case_name) {
            (Type::Option(t), "some") | (Type::Result(t, _), "ok") => vec![(**t).clone()],
            (Type::Result(_, t), "err") => vec![(**t).clone()],
            (Type::Variant(name), _) => self.variants[name]
                .find_case(case_name)
                .map_or_else(Vec::new, |(_, case)| case.payload.clone()),
            _ => vec![],
        }
    }

    // --- integers ---

    fn int_call(&mut self, name: &str, args: Vec<Expr>) -> Expr {
        self.wide = true;
        call(&format!("contract-int--{name}"), args)
    }

    /// An integer of any type as an `int`.
    fn int(&mut self, value: Lowered) -> Int {
        let Lowered { expr, ty, held } = value;
        if let Some(Held { range, wide }) = held {
            return Int { expr, range, wide };
        }
        if let Expr::Int { value, .. } = expr
            && !(ty == Type::U64 && value < 0)
        {
            return Int {
                expr: Expr::Int {
                    value,
                    ty: Type::S64,
                },
                range: Range::new(value.into(), value.into()),
                wide: false,
            };
        }
        let range = Range::of(&ty);
        let wide = !range.within(&Type::S64);
        let expr = ascribe(expr, Type::S64);
        let expr = if wide {
            self.int_call("of-u64", vec![expr])
        } else {
            expr
        };
        Int { expr, range, wide }
    }

    fn widened(&mut self, n: Int) -> Expr {
        if n.wide {
            n.expr
        } else {
            self.int_call("of-s64", vec![n.expr])
        }
    }

    fn arithmetic(&mut self, op: &ContractOp, a: Int, b: Int) -> Int {
        let range = a.range.combine(op, b.range);
        let wide = a.wide || b.wide || !range.within(&Type::S64);
        let name = match op {
            ContractOp::Add => "add",
            ContractOp::Sub => "sub",
            _ => "mul",
        };
        let expr = if wide {
            let args = vec![self.widened(a), self.widened(b)];
            self.int_call(name, args)
        } else {
            instr(&format!("i64.{name}"), vec![a.expr, b.expr])
        };
        Int { expr, range, wide }
    }

    /// `a op b`, an s32 0/1, for a comparison or `Same`.
    fn compare(&mut self, op: &ContractOp, a: Lowered, b: Lowered) -> Expr {
        let name = match op {
            ContractOp::Lt => "lt",
            ContractOp::Le => "le",
            ContractOp::Gt => "gt",
            ContractOp::Ge => "ge",
            _ => "eq",
        };
        let signed = if name == "eq" { "" } else { "_s" };
        if a.ty == Type::U64 && b.ty == Type::U64 {
            let unsigned = signed.replace('s', "u");
            return instr(&format!("i64.{name}{unsigned}"), vec![a.expr, b.expr]);
        }
        let (a, b) = (self.int(a), self.int(b));
        if a.wide || b.wide {
            let args = vec![self.widened(a), self.widened(b)];
            let order = self.int_call("compare", args);
            return instr(&format!("i32.{name}{signed}"), vec![order, s32(0)]);
        }
        instr(&format!("i64.{name}{signed}"), vec![a.expr, b.expr])
    }

    // --- operators ---

    fn operator(&mut self, op: &ContractOp, args: &[Expr], scope: &Scope) -> Result<Lowered> {
        let truth = |value: bool| Expr::Int {
            value: value.into(),
            ty: Type::Bool,
        };
        match op {
            ContractOp::And | ContractOp::Or => {
                let (last, first) = args.split_last().expect("at least one condition");
                let mut all = ascribe(self.lower(last, scope)?.expr, Type::Bool);
                for arg in first.iter().rev() {
                    let cond = self.lower(arg, scope)?.expr;
                    all = if *op == ContractOp::And {
                        branch(cond, all, truth(false))
                    } else {
                        branch(cond, truth(true), all)
                    };
                }
                Ok(Lowered::new(all, Type::Bool))
            }
            ContractOp::Not => {
                let cond = self.lower(&args[0], scope)?.expr;
                let not = branch(cond, truth(false), truth(true));
                Ok(Lowered::new(not, Type::Bool))
            }
            ContractOp::Implies => {
                let cond = self.lower(&args[0], scope)?.expr;
                let then = ascribe(self.lower(&args[1], scope)?.expr, Type::Bool);
                Ok(Lowered::new(branch(cond, then, truth(true)), Type::Bool))
            }
            ContractOp::Same => {
                let a = self.lower(&args[0], scope)?;
                let b = self.lower(&args[1], scope)?;
                Ok(Lowered::bool(if is_integer(&a.ty) {
                    self.compare(op, a, b)
                } else {
                    self.same(&a.ty.clone(), a.expr, b.expr)
                }))
            }
            ContractOp::Add | ContractOp::Sub | ContractOp::Mul => {
                let mut ints = Vec::new();
                for arg in args {
                    let value = self.lower(arg, scope)?;
                    ints.push(self.int(value));
                }
                if let [_] = ints.as_slice() {
                    let zero = Lowered::new(s32(0), Type::S32);
                    ints.insert(0, self.int(zero));
                }
                let total = ints
                    .into_iter()
                    .reduce(|a, b| self.arithmetic(op, a, b))
                    .expect("at least one integer");
                Ok(Lowered::int(total))
            }
            ContractOp::Lt | ContractOp::Le | ContractOp::Gt | ContractOp::Ge => {
                let first = self.lower(&args[0], scope)?;
                Ok(Lowered::bool(self.chain(op, first, &args[1..], scope)?))
            }
            ContractOp::Forall(name) | ContractOp::Exists(name) => {
                let forall = matches!(op, ContractOp::Forall(_));
                self.quantifier(forall, name, args, scope)
            }
        }
    }

    /// `(op first rest ...)`, each value computed once and only while the chain holds.
    fn chain(
        &mut self,
        op: &ContractOp,
        first: Lowered,
        rest: &[Expr],
        scope: &Scope,
    ) -> Result<Expr> {
        let next = self.lower(&rest[0], scope)?;
        if rest.len() == 1 {
            return Ok(self.compare(op, first, next));
        }
        let name = self.fresh("next");
        let held = next.variable();
        let again = || Lowered {
            expr: var(&name),
            ty: held.ty.clone(),
            held: held.held,
        };
        let here = self.compare(op, first, again());
        let more = self.chain(op, again(), &rest[1..], scope)?;
        // `first` is outside the binding, whose name is new.
        Ok(bind(&name, next.expr, branch(here, more, s32(0))))
    }

    /// A loop over a range or a list: a function of its position, its end and the variables
    /// the condition uses, which calls itself last.
    fn quantifier(
        &mut self,
        forall: bool,
        name: &str,
        args: &[Expr],
        scope: &Scope,
    ) -> Result<Lowered> {
        let (body, range) = args.split_last().expect("a quantifier has a body");
        let mut ends = Vec::new();
        for e in range {
            ends.push(self.lower(e, scope)?);
        }
        let element = match ends.as_slice() {
            [list] => match &list.ty {
                Type::List(t) => Variable {
                    ty: (**t).clone(),
                    held: None,
                },
                other => bail!("a quantifier over {other:?}"),
            },
            [low, high] if low.ty == high.ty && low.ty != Type::Int => low.variable(),
            _ => {
                let ints: Vec<Int> = ends.drain(..).map(|e| self.int(e)).collect();
                // The variable goes from the first to the second, which it may reach.
                let held = Held {
                    range: ints[0].range.join(ints[1].range),
                    wide: ints[0].wide || ints[1].wide,
                };
                for n in ints {
                    let expr = if held.wide { self.widened(n) } else { n.expr };
                    ends.push(Lowered {
                        expr,
                        ty: Type::Int,
                        held: Some(held),
                    });
                }
                ends[0].variable()
            }
        };

        let mut inner = scope.clone();
        inner.insert(name.to_string(), element.clone());
        let condition = self.lower(body, &inner)?.expr;
        let mut captured: Vec<(String, Type)> = scope
            .iter()
            .filter(|(n, v)| *n != name && !is_unit_type(&v.ty) && mentions(&condition, n))
            .map(|(n, v)| (n.clone(), v.code_type()))
            .collect();
        captured.sort_by(|a, b| a.0.cmp(&b.0));

        let function = self.fresh("quantifier");
        let (over, position) = (self.fresh("over"), self.fresh("at"));
        let element_type = element.code_type();
        let over_list = ends.len() == 1;
        let (position, params, start) = if over_list {
            let list = Type::List(Box::new(element_type));
            let list_expr = ends.remove(0).expr;
            let params = vec![(position.clone(), Type::S32), (over.clone(), list)];
            (position, params, vec![s32(0), list_expr])
        } else {
            let params = vec![
                (name.to_string(), element_type.clone()),
                (over.clone(), element_type),
            ];
            let start = ends.into_iter().map(|e| e.expr).collect();
            (name.to_string(), params, start)
        };
        let at = |v: &str| Lowered {
            expr: var(v),
            ty: element.ty.clone(),
            held: element.held,
        };
        let (more, next) = if over_list {
            let len = Expr::ListLen {
                list: Box::new(var(&over)),
            };
            (
                instr("i32.lt_s", vec![var(&position), len]),
                instr("i32.add", vec![var(&position), s32(1)]),
            )
        } else {
            (
                self.compare(&ContractOp::Lt, at(name), at(&over)),
                self.successor(at(name)),
            )
        };
        let mut again = vec![next, var(&over)];
        again.extend(captured.iter().map(|(n, _)| var(n)));
        let again = call(&function, again);
        let step = if forall {
            branch(condition, again, s32(0))
        } else {
            branch(condition, s32(1), again)
        };
        let step = if over_list {
            let element = Expr::ListGet {
                list: Box::new(var(&over)),
                index: Box::new(var(&position)),
            };
            bind(name, element, step)
        } else {
            step
        };
        let params: Vec<_> = params.into_iter().chain(captured.iter().cloned()).collect();
        self.declare(&function, &params, Type::S32);
        self.define(&function, params, branch(more, step, s32(forall.into())));

        let mut args = start;
        args.extend(captured.iter().map(|(n, _)| var(n)));
        Ok(Lowered::bool(call(&function, args)))
    }

    /// The integer after `value`, which is below another of its type, held as it is.
    fn successor(&mut self, value: Lowered) -> Expr {
        match (&value.ty, value.held) {
            (_, Some(Held { wide: true, .. })) => {
                let one = Expr::Int {
                    value: 1,
                    ty: Type::S64,
                };
                let one = self.int_call("of-s64", vec![one]);
                self.int_call("add", vec![value.expr, one])
            }
            (Type::U8 | Type::U16, _) => {
                let next = instr("i32.add", vec![value.expr, s32(1)]);
                ascribe(next, value.ty)
            }
            (ty, _) => {
                let ty = if *ty == Type::Int { &Type::S64 } else { ty };
                let one = Expr::Int {
                    value: 1,
                    ty: ty.clone(),
                };
                let width = if type_size(ty) == 8 { "i64" } else { "i32" };
                instr(&format!("{width}.add"), vec![value.expr, one])
            }
        }
    }

    // --- structural equality ---

    /// Whether `a` and `b`, both of type `ty`, are the same: an s32 0/1. Each is used once.
    fn same(&mut self, ty: &Type, a: Expr, b: Expr) -> Expr {
        let equal = |instruction: &str, a, b| instr(instruction, vec![a, b]);
        match ty {
            // Limbs, being in a tuple.
            Type::Int => {
                let order = self.int_call("compare", vec![a, b]);
                instr("i32.eq", vec![order, s32(0)])
            }
            Type::S32 | Type::U8 | Type::U16 | Type::U32 | Type::Bool => equal("i32.eq", a, b),
            Type::S64 | Type::U64 => equal("i64.eq", a, b),
            Type::Resource(_) | Type::Borrow(_) => {
                let handle = |e| internal(Internal::Retype(Type::S32), e);
                equal("i32.eq", handle(a), handle(b))
            }
            Type::Str => Expr::StringEq {
                left: Box::new(a),
                right: Box::new(b),
            },
            Type::Any => {
                let bytes = |e| Box::new(internal(Internal::Retype(Type::Str), e));
                Expr::StringEq {
                    left: bytes(a),
                    right: bytes(b),
                }
            }
            // There is only one, and no way to pass it.
            Type::Tuple(fields) if fields.is_empty() => s32(1),
            _ => call(&self.same_function(ty), vec![a, b]),
        }
    }

    fn same_function(&mut self, ty: &Type) -> String {
        if let Some((_, name)) = self.sames.iter().find(|(t, _)| t == ty) {
            return name.clone();
        }
        let name = self.fresh("same");
        // Before its body, which for a recursive type calls it.
        self.sames.push((ty.clone(), name.clone()));
        let (a, b) = ("a".to_string(), "b".to_string());
        let params = vec![(a.clone(), code_type(ty)), (b.clone(), code_type(ty))];
        self.declare(&name, &params, Type::S32);
        let body = match ty {
            Type::F32 | Type::F64 => {
                let width = if *ty == Type::F32 { "f32" } else { "f64" };
                let test = |op: &str, x: &str, y: &str| {
                    instr(&format!("{width}.{op}"), vec![var(x), var(y)])
                };
                // NaN is the same as NaN, so that a value is the same as itself.
                let nans = instr("i32.and", vec![test("ne", &a, &a), test("ne", &b, &b)]);
                branch(test("eq", &a, &b), s32(1), nans)
            }
            Type::Record(record) => {
                let fields = self.records[record].fields.clone();
                let field = |f: &RecordField, of: &str| Expr::RecordAccess {
                    record_name: record.clone(),
                    field_name: f.name.clone(),
                    expr: Box::new(var(of)),
                };
                let fields = fields
                    .iter()
                    .map(|f| (f.ty.clone(), field(f, &a), field(f, &b)));
                self.all_same(fields.collect())
            }
            Type::Tuple(types) => {
                let field = |i, of: &str| internal(Internal::TupleField(i), var(of));
                let fields = types
                    .iter()
                    .enumerate()
                    .map(|(i, ty)| (ty.clone(), field(i, &a), field(i, &b)));
                self.all_same(fields.collect())
            }
            Type::List(element) => {
                let len = |of: &str| Expr::ListLen {
                    list: Box::new(var(of)),
                };
                let from = self.fresh("same-from");
                let mut all = params.clone();
                all.push(("i".to_string(), Type::S32));
                self.declare(&from, &all, Type::S32);
                let get = |of: &str| Expr::ListGet {
                    list: Box::new(var(of)),
                    index: Box::new(var("i")),
                };
                let next = instr("i32.add", vec![var("i"), s32(1)]);
                let rest = call(&from, vec![var(&a), var(&b), next]);
                let here = self.same(element, get(&a), get(&b));
                let more = instr("i32.lt_s", vec![var("i"), len(&a)]);
                let body = branch(more, branch(here, rest, s32(0)), s32(1));
                self.define(&from, all, body);
                branch(
                    instr("i32.eq", vec![len(&a), len(&b)]),
                    call(&from, vec![var(&a), var(&b), s32(0)]),
                    s32(0),
                )
            }
            _ => {
                let names: Vec<String> = match ty {
                    Type::Option(_) => vec!["some".into(), "none".into()],
                    Type::Result(..) => vec!["ok".into(), "err".into()],
                    Type::Variant(v) => {
                        let cases = self.variants[v].cases.iter();
                        cases.map(|c| c.name.clone()).collect()
                    }
                    other => bail_type(other),
                };
                // `_` can't stand for a case with a linear payload.
                let any = [arm("_", vec![], s32(0))];
                let by_name = refuse_wildcard_over_linear(&any, ty, &self.variants).is_err();
                let mut arms = Vec::new();
                for case in &names {
                    let types = self.payload(ty, case);
                    let bindings = |of: &str| -> Vec<String> {
                        (0..types.len()).map(|i| format!("{of}{i}")).collect()
                    };
                    let (left, right) = (bindings(&a), bindings(&b));
                    let fields = types.iter().zip(left.iter().zip(&right));
                    let fields = fields.map(|(ty, (l, r))| (ty.clone(), var(l), var(r)));
                    let all = self.all_same(fields.collect());
                    let mut other = vec![arm(case, right, all)];
                    if by_name {
                        for case in names.iter().filter(|n| *n != case) {
                            let unused =
                                (0..self.payload(ty, case).len()).map(|i| format!("{b}{i}"));
                            other.push(arm(case, unused.collect(), s32(0)));
                        }
                    } else if names.len() > 1 {
                        other.push(arm("_", vec![], s32(0)));
                    }
                    let other = Expr::Match {
                        expr: Box::new(var(&b)),
                        cases: other,
                    };
                    arms.push(arm(case, left, other));
                }
                Expr::Match {
                    expr: Box::new(var(&a)),
                    cases: arms,
                }
            }
        };
        self.define(&name, params, body);
        name
    }

    /// Whether every pair is the same. The last is a tail call, so a long chain of one
    /// recursive case takes constant stack.
    fn all_same(&mut self, pairs: Vec<(Type, Expr, Expr)>) -> Expr {
        let mut all: Option<Expr> = None;
        for (ty, a, b) in pairs.into_iter().rev() {
            let here = self.same(&ty, a, b);
            all = Some(match all {
                Some(rest) => branch(here, rest, s32(0)),
                None => here,
            });
        }
        all.unwrap_or_else(|| s32(1))
    }
}

fn bail_type(ty: &Type) -> ! {
    unreachable!("{ty:?} has no cases")
}
