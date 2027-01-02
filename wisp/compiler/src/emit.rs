//! Compiled Wisp (docs/changes/WISP-COMPILER.md, milestone M2): a Wisp module, and the
//! modules it requires, emitted as Granite source over the Wisp runtime
//! (wisp/interpreter/runtime.wisp), which Granite compiles to a Pack package.
//!
//! Every Wisp value is the runtime's `value`. A top-level `(define f (lambda ...))` becomes
//! a Granite fn; any other top-level define becomes a nullary fn giving its value, evaluated
//! once on first use and kept (the interpreter evaluates it once, at load).
//! A lambda used as a value becomes the runtime's closure variant with body
//! `(compiled-entry id captures)` and home `#compiled`. A generated dispatcher switches
//! on the id (Granite has no indirect calls). A builtin is
//! called by name through the runtime's `call-builtin`. A failure in any argument is
//! returned at once, as the interpreter returns it. Every compiled function entry charges
//! one step from `$wisp-steps`, so compiled code never runs unmetered: a loop is a function
//! calling itself.
//!
//! The subset is what field's eventmodel.wisp and the standard library's list and str
//! modules use: `module`, `provide`, `require`, `define`, `record`, `lambda`, `let`, `if`,
//! `begin`, `and`, `or`, `cond`, `quote`, `match`, `(ok e)`, `(err e)`, `(list-new T)`,
//! literals and calls. Anything else is refused with the form named, never compiled
//! differently from the interpreter.
//!
//! A record is the runtime's own `aggregate`, its type entered in the package's `$types` on
//! first use, so constructors, accessors, type checks and `match` are the runtime's.

use crate::contract;
use crate::read::{Control, Form, MatchArm, NumberType, Slot, check_builtin, read_forms};
use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};

/// One Wisp module: its name, what it provides (with any contract), what it requires, and
/// its top-level defines in order.
#[derive(Debug, Clone)]
pub(crate) struct WispModule {
    pub name: String,
    pub provides: Vec<String>,
    macros: BTreeSet<String>,
    /// Public constructor spelling to declaring module and record index.
    exported_records: BTreeMap<String, (usize, usize)>,
    type_scope: TypeScope,
    record_labels: BTreeMap<String, String>,
    /// Number of preceding definitions at each record declaration.
    record_positions: Vec<usize>,
    pub contracts: Vec<(String, Form)>,
    pub requires: Vec<Require>,
    pub defines: Vec<(String, Form)>,
    /// `(record NAME (field type) ...)`: the name and its fields, in order
    pub records: Vec<(String, Vec<(String, Form)>)>,
    /// the file it was read from
    pub path: PathBuf,
}

/// `(require SET "path")`: the file, and what it brings in from it.
#[derive(Debug, Clone)]
pub(crate) struct Require {
    /// Index in the dependency-first module graph.
    module: usize,
    /// Local and provider names selected by the shared frontend.
    names: Vec<(String, String)>,
}

impl WispModule {
    /// Preserve the nominal owner across re-exports. A filtered import
    /// carries only the field accessors actually brought into scope.
    fn link_records(&mut self, earlier: &[Self]) -> Result<(), String> {
        let mut fields = BTreeSet::new();
        for public in &self.provides {
            if let Some(index) = self.records.iter().position(|(name, _)| name == public) {
                self.exported_records
                    .insert(public.clone(), (earlier.len(), index));
                fields.extend(
                    self.records[index]
                        .1
                        .iter()
                        .map(|(field, _)| format!("{public}.{field}")),
                );
            } else if !self.defines.iter().any(|(n, _)| n == public) {
                for r in &self.requires {
                    let provider = &earlier[r.module];
                    let Some((_, original)) = r.names.iter().find(|(alias, _)| alias == public)
                    else {
                        continue;
                    };
                    if let Some(&(owner, index)) = provider.exported_records.get(original) {
                        self.exported_records.insert(public.clone(), (owner, index));
                        for (field, _) in &earlier[owner].records[index].1 {
                            let alias = format!("{public}.{field}");
                            if r.names.iter().any(|(local, _)| local == &alias) {
                                fields.insert(alias);
                            }
                        }
                    }
                }
            }
        }
        for field in fields {
            if !self.provides.contains(&field) {
                self.provides.push(field);
            }
        }

        // Preserve the historical bare spelling only when it has one owner.
        let mut bare = BTreeMap::new();
        for r in &self.requires {
            for (_, public) in &r.names {
                let Some(&(owner, index)) = earlier[r.module].exported_records.get(public) else {
                    continue;
                };
                let provider = &earlier[owner];
                let name = &provider.records[index].0;
                let target = (provider.name.clone(), name.clone());
                let slot = bare
                    .entry(name.clone())
                    .or_insert_with(|| Some(target.clone()));
                if slot.as_ref() != Some(&target) {
                    *slot = None;
                }
            }
        }
        self.type_scope
            .extend(bare.into_iter().filter_map(|(n, t)| Some((n, t?))));
        // Keep aliases separate from declaration identity, including re-exports.
        for r in &self.requires {
            for (alias, public) in &r.names {
                if let Some(&(owner, index)) = earlier[r.module].exported_records.get(public) {
                    let provider = &earlier[owner];
                    self.type_scope.insert(
                        alias.clone(),
                        (provider.name.clone(), provider.records[index].0.clone()),
                    );
                }
            }
        }
        for (name, _) in &self.records {
            self.type_scope
                .insert(name.clone(), (self.name.clone(), name.clone()));
        }
        // Resolve fields at the point of declaration. Contracts see the
        // completed interface, including aliases defined after provide.
        let mut next = 0;
        for index in 0..self.record_positions.len() {
            let end = self.record_positions[index];
            self.link_aliases(earlier, next..end);
            next = end;
            for (_, ty) in &mut self.records[index].1 {
                *ty = resolve_type(ty, &self.name, &|home| {
                    if home == self.name {
                        Some(&self.type_scope)
                    } else {
                        earlier
                            .iter()
                            .find(|m| m.name == home)
                            .map(|m| &m.type_scope)
                    }
                });
                check_ambiguity(ty, &self.type_scope)?;
            }
        }
        self.link_aliases(earlier, next..self.defines.len());
        let scope = |home: &str| {
            if home == self.name {
                Some(&self.type_scope)
            } else {
                earlier
                    .iter()
                    .find(|m| m.name == home)
                    .map(|m| &m.type_scope)
            }
        };
        for (_, contract) in &mut self.contracts {
            *contract = resolve_type(contract, &self.name, &scope);
            check_ambiguity(contract, &self.type_scope)?;
        }
        Ok(())
    }

    fn link_aliases(&mut self, earlier: &[Self], range: std::ops::Range<usize>) {
        for (alias, expr) in &self.defines[range] {
            let Some(name) = sym(expr) else { continue };
            let scope = match expr {
                Form::Home { module, .. } if module != &self.name => earlier
                    .iter()
                    .find(|m| &m.name == module)
                    .map(|m| &m.type_scope),
                _ => Some(&self.type_scope),
            };
            let Some(target) = scope.and_then(|s| s.get(name)).cloned() else {
                continue;
            };
            let (owner, record) = self.type_scope.entry(alias.clone()).or_insert(target);
            if self.provides.contains(alias) {
                let (module, records) = if owner == &self.name {
                    (earlier.len(), &self.records)
                } else {
                    let Some(index) = earlier.iter().position(|m| &m.name == owner) else {
                        continue;
                    };
                    (index, &earlier[index].records)
                };
                if let Some(index) = records.iter().position(|(n, _)| n == record) {
                    self.exported_records.insert(alias.clone(), (module, index));
                }
            }
        }
    }

    /// Whether the module may keep state. Wisp has no set!, so state is a vector or map a
    /// top-level define holds (hash-map, make-vector, list->vector, vector-copy, ... or a
    /// helper that returns one). A module is stateless only if every top-level define is a
    /// lambda, or a literal, a name, or known-pure builtins and forms over those (stateless()
    /// below); anything else counts as stateful (lux, ivo). A false positive refuses a bundle
    /// by name; a false negative would run two copies of its state silently.
    pub fn stateful(&self) -> bool {
        self.defines
            .iter()
            .any(|(_, v)| !matches!(v, Form::Control(Control::Lambda { .. })) && !pure(v))
    }

    /// Whether the interpreted code that requires this module, compiled, can be given
    /// everything it provides: contracted functions, and its own records with their
    /// accessors. Anything else would be an unbound symbol there, found only when the bundle
    /// runs, so it is refused as the bundle is built.
    pub fn check_exports(&self) -> Result<(), String> {
        if let Some(name) = self.macros.first() {
            return Err(format!(
                "{}: compiled modules cannot export macro {name}",
                self.name
            ));
        }
        let provided = |n: &str| self.provides.iter().any(|p| p == n);
        for p in &self.provides {
            let own_record = self.records.iter().any(|(r, _)| r == p);
            if own_record || self.contracts.iter().any(|(c, _)| c == p) {
                continue;
            }
            let accessor_of = self.records.iter().find_map(|(r, fields)| {
                let field = p.strip_prefix(r.as_str())?.strip_prefix('.')?;
                fields.iter().any(|(f, _)| f == field).then_some(r)
            });
            let define = self.defines.iter().find(|(n, _)| n == p).map(|(_, v)| v);
            let why = match (accessor_of, define) {
                (Some(r), _) if provided(r) => continue,
                (Some(r), _) => format!("it provides {p} without its record: provide {r}"),
                (None, Some(Form::Control(Control::Lambda { .. }))) => {
                    format!(
                        "every function it provides needs a contract (contract-out): {p} has none"
                    )
                }
                (None, Some(_)) => format!(
                    "it provides {p}, a value: interpreted code would get a copy. Provide a function that gives it, with a contract"
                ),
                (None, None) => format!(
                    "it provides {p}, which module {} only requires: require it from the module that defines it",
                    self.name
                ),
            };
            return Err(format!("module {} can't be compiled as {why}", self.name));
        }
        Ok(())
    }
}

/// Builtins that return a fresh immutable value from their arguments: strings, numbers,
/// immutable lists. Nothing that makes a vector, a map or calls a host.
const PURE_BUILTINS: &[&str] = &[
    "string-ref",
    "string-append",
    "substring",
    "string-len",
    "string=?",
    "string-index",
    "number->string",
    "string->number",
    "+",
    "-",
    "*",
    "/",
    "=",
    "<",
    ">",
    "<=",
    ">=",
    "not",
    "list",
    "cons",
    "car",
    "cdr",
    "length",
    "null?",
    "list-get",
    "list-len",
    "list-new",
    "list-push",
    "error-text",
    "s32",
    "s64",
    "u8",
    "u16",
    "u32",
    "u64",
    "f32",
    "f64",
];

/// A define's value made only of literals, names and pure builtins and forms over those.
fn pure(e: &Form) -> bool {
    match e {
        Form::Int { .. }
        | Form::Float { .. }
        | Form::Str(..)
        | Form::Bytes(..)
        | Form::Home { .. }
        | Form::Private { .. }
        | Form::Local { .. }
        | Form::Sym(..) => true,
        Form::Control(Control::Cond { clauses, call }) => {
            clauses[1..]
                .iter()
                .all(|c| items(c).is_some_and(|xs| xs.iter().all(pure)))
                && call[1..].iter().all(pure)
        }
        Form::Control(Control::If { test, yes, no }) => pure(test) && pure(yes) && pure(no),
        Form::Control(Control::Begin(body)) => body.iter().all(pure),
        Form::Control(Control::Let { bindings, body }) => {
            bindings.iter().all(|b| pure(&b.initializer)) && body.iter().all(pure)
        }
        Form::Control(Control::Lambda { .. } | Control::Match { .. } | Control::Invalid(_)) => {
            false
        }
        Form::List(v) => match v.first().and_then(sym) {
            Some("quote") => true,
            Some("and" | "or" | "cond") => v[1..].iter().all(|x| match x {
                Form::List(c) if sym(&v[0]) == Some("cond") => c.iter().all(pure),
                x => pure(x),
            }),
            Some(h) if PURE_BUILTINS.contains(&h) => v[1..].iter().all(pure),
            _ => false,
        },
    }
}

fn sym(e: &Form) -> Option<&str> {
    match e {
        Form::Sym(s) | Form::Home { name: s, .. } => Some(s),
        Form::Local { key, .. } | Form::Private { key, .. } => Some(key),
        _ => None,
    }
}

fn items(e: &Form) -> Option<&[Form]> {
    match e {
        Form::List(v) => Some(v),
        _ => None,
    }
}

fn parameter_slots(params: &[Slot]) -> Vec<String> {
    params.iter().map(|p| p.key.clone()).collect()
}

/// Decode one module after its dependencies have been linked in the frontend.
fn read_module(path: &Path, forms: Vec<Form>, deps: Vec<usize>) -> Result<WispModule, String> {
    let mut deps = deps.into_iter();
    let mut macros = Vec::new();
    let [module] = forms.as_slice() else {
        return Err(format!(
            "{}: a compiled file holds one (module ...)",
            path.display()
        ));
    };
    let parts = items(module).unwrap_or(&[]);
    if parts.len() < 2 || sym(&parts[0]) != Some("module") {
        return Err(format!("{}: expected (module NAME ...)", path.display()));
    }
    let name = sym(&parts[1])
        .ok_or("module name must be a symbol")?
        .to_string();
    let mut m = WispModule {
        name,
        provides: vec![],
        macros: BTreeSet::new(),
        exported_records: BTreeMap::new(),
        type_scope: BTreeMap::new(),
        record_labels: BTreeMap::new(),
        record_positions: vec![],
        contracts: vec![],
        requires: vec![],
        defines: vec![],
        records: vec![],
        path: path.to_path_buf(),
    };
    for form in &parts[2..] {
        let f = items(form).ok_or_else(|| format!("{}: a bare atom at top level", m.name))?;
        match f.first().and_then(sym) {
            Some("provide") => {
                for p in &f[1..] {
                    if let Some(s) = sym(p) {
                        m.provides.push(s.to_string());
                    } else if let Some(c) =
                        items(p).filter(|c| c.first().and_then(sym) == Some("contract-out"))
                    {
                        for entry in &c[1..] {
                            let e =
                                items(entry).ok_or("contract-out entries are (name contract)")?;
                            let n = e
                                .first()
                                .and_then(sym)
                                .ok_or("contract-out entry needs a name")?;
                            m.provides.push(n.to_string());
                            if let Some(contract) = e.get(1) {
                                m.contracts.push((n.to_string(), contract.clone()));
                            }
                        }
                    } else {
                        return Err(format!(
                            "{}: provide takes names or (contract-out ...)",
                            m.name
                        ));
                    }
                }
            }
            Some("require") => {
                let mut names = vec![];
                for entry in f.get(1).and_then(items).ok_or("missing import table")? {
                    let [local, original] = items(entry).ok_or("invalid import")? else {
                        return Err("invalid import".into());
                    };
                    names.push((
                        sym(local).ok_or("missing local")?.to_owned(),
                        sym(original).ok_or("missing export")?.to_owned(),
                    ));
                }
                m.requires.push(Require {
                    module: deps.next().ok_or("missing provider")?,
                    names,
                });
            }
            Some("define") => {
                // (define (name param ...) body ...) is (define name (lambda (param ...) body ...))
                if let Some(Form::List(header)) = f.get(1) {
                    let n = header.first().and_then(sym).ok_or("define needs a name")?;
                    if f.len() < 3 {
                        return Err(format!("{}: define {n} needs a body", m.name));
                    }
                    return Err("invalid definition header".into());
                }
                let n = f.get(1).and_then(sym).ok_or("define needs a name")?;
                let v = f.get(2).ok_or("define needs a value")?;
                if f.len() != 3 {
                    return Err(format!("{}: define expects name and expression", m.name));
                }
                // A definition always evaluates its initializer on load.
                if let Form::Control(Control::Invalid(reason)) = v {
                    return Err(format!("{}.{}: {reason}", m.name, n));
                }
                m.defines.push((n.to_string(), v.clone()));
            }
            Some("record") => {
                let n = f.get(1).and_then(sym).ok_or("record needs a name")?;
                let mut fields: Vec<(String, Form)> = Vec::new();
                for field in &f[2..] {
                    let (fname, ty) = match items(field) {
                        Some([fname, ty]) => (fname, ty),
                        Some([fname, colon, ty]) if sym(colon) == Some(":") => (fname, ty),
                        _ => {
                            return Err(format!("{}: record {n}: fields are (name type)", m.name));
                        }
                    };
                    let fname = sym(fname).ok_or("a record field's name is a symbol")?;
                    if fields.iter().any(|(x, _)| x == fname) {
                        return Err(format!("{}: record {n}: duplicate field {fname}", m.name));
                    }
                    fields.push((fname.to_string(), ty.clone()));
                }
                if let Form::Private { name, .. } = &f[1] {
                    m.record_labels.insert(n.into(), name.clone());
                }
                m.record_positions.push(m.defines.len());
                m.records.push((n.to_string(), fields));
            }
            Some("defmacro" | "define-syntax") => {}
            Some(" transformer-names") => {
                for item in &f[1..] {
                    let [name, legacy] = items(item).ok_or("invalid transformer")? else {
                        return Err("invalid transformer".into());
                    };
                    macros.push((
                        sym(name).ok_or("missing transformer name")?,
                        sym(legacy) == Some("true"),
                    ));
                }
            }
            other => {
                return Err(format!(
                    "{}: top-level form {other:?} isn't in the compiled subset",
                    m.name
                ));
            }
        }
    }
    if deps.next().is_some() {
        return Err("unused provider".into());
    }
    for (name, legacy) in macros {
        if m.provides.iter().any(|p| p == name) {
            if legacy {
                return Err(format!("{}: cannot provide defmacro {name}", m.name));
            }
            m.macros.insert(name.to_string());
        }
    }
    m.provides.retain(|p| !m.macros.contains(p));
    Ok(m)
}

/// A record a module's contracts may name: the module that declares it, its name, its fields.
pub(crate) type VisibleRecord = (String, String, Fields);

/// The records `entry`'s contracts may name: its own, and each record a module it
/// requires provides, with the module that declares it (contract::Records).
pub(crate) fn visible_records(entry: &WispModule, modules: &[WispModule]) -> Vec<VisibleRecord> {
    // Follow field dependencies too. A public record can contain a private
    // record. Register its schema before its parent without exporting it.
    fn visit(
        t: &Form,
        modules: &[WispModule],
        seen: &mut BTreeSet<(String, String)>,
        out: &mut Vec<VisibleRecord>,
    ) {
        match t {
            Form::Home { name, module } if seen.insert((module.clone(), name.clone())) => {
                let owner = modules.iter().find(|m| &m.name == module).unwrap();
                let (_, fields) = owner.records.iter().find(|(n, _)| n == name).unwrap();
                for (_, field) in fields {
                    visit(field, modules, seen, out);
                }
                out.push((module.clone(), name.clone(), fields.clone()));
            }
            Form::List(parts) => {
                for part in parts.iter().skip(1) {
                    visit(part, modules, seen, out);
                }
            }
            _ => {}
        }
    }
    let mut seen = BTreeSet::new();
    let mut out = Vec::new();
    for (name, _) in &entry.records {
        if entry.provides.contains(name) {
            visit(
                &Form::Home {
                    name: name.clone(),
                    module: entry.name.clone(),
                },
                modules,
                &mut seen,
                &mut out,
            );
        }
    }
    for (_, contract) in &entry.contracts {
        visit(contract, modules, &mut seen, &mut out);
    }
    out
}

/// A required path: "./x.wisp" beside the requiring file, otherwise under one of the
/// roots (the standard library's "std/list.wisp").
fn resolve(from: &Path, rel: &str, roots: &[PathBuf]) -> Result<PathBuf, String> {
    if let Some(local) = rel.strip_prefix("./") {
        let p = from.parent().unwrap_or(Path::new(".")).join(local);
        return Ok(p);
    }
    for root in roots {
        let p = root.join(rel);
        if p.exists() {
            return Ok(p);
        }
    }
    Err(format!("require \"{rel}\": not found under {roots:?}"))
}

/// A module and everything it requires, dependencies first, each once.
pub(crate) fn load_modules(
    entry: &Path,
    roots: &[PathBuf],
    runtime: &Path,
) -> Result<Vec<WispModule>, String> {
    #[derive(Default)]
    struct Graph {
        active: Vec<PathBuf>,
        loaded: BTreeMap<PathBuf, usize>,
        modules: Vec<WispModule>,
    }
    impl Graph {
        fn visit(
            &mut self,
            path: &Path,
            roots: &[PathBuf],
            frontend: &mut crate::interpreter::FrontendSession,
        ) -> Result<usize, String> {
            let key =
                std::fs::canonicalize(path).map_err(|e| format!("{}: {e}", path.display()))?;
            if let Some(index) = self.loaded.get(&key) {
                return Ok(*index);
            }
            if let Some(start) = self.active.iter().position(|p| p == &key) {
                let cycle = self.active[start..]
                    .iter()
                    .chain([&key])
                    .map(|p| p.display().to_string())
                    .collect::<Vec<_>>()
                    .join(" -> ");
                return Err(format!("module dependency cycle: {cycle}"));
            }
            self.active.push(key.clone());
            let text =
                std::fs::read_to_string(path).map_err(|e| format!("{}: {e}", path.display()))?;
            let mut deps = vec![];
            let mut providers = vec![];
            for form in frontend.dependencies(path, &text)? {
                let Form::Str(rel) = form else {
                    return Err(format!(
                        "{}: expected a literal module path",
                        path.display()
                    ));
                };
                let id = self.visit(&resolve(path, &rel, roots)?, roots, frontend)?;
                deps.push(id);
                let provider = &self.modules[id];
                let mut names = vec![provider.name.clone()];
                names.extend(provider.provides.iter().chain(&provider.macros).cloned());
                providers.push(names);
            }
            let mut m = read_module(path, frontend.expand(path, &text, providers)?, deps)?;
            m.link_records(&self.modules)?;
            self.active.pop();
            if let Some(prior) = self.modules.iter().find(|other| other.name == m.name) {
                return Err(format!(
                    "module {} defined in both {} and {}",
                    m.name,
                    prior.path.display(),
                    path.display()
                ));
            }
            let index = self.modules.len();
            self.loaded.insert(key, index);
            self.modules.push(m);
            Ok(index)
        }
    }
    let mut graph = Graph::default();
    graph.visit(entry, roots, &mut crate::read::frontend(runtime)?)?;
    Ok(graph.modules)
}

/// A Wisp name as part of a Granite identifier.
fn mangle(name: &str) -> String {
    let mut s = String::new();
    for c in name.chars() {
        match c {
            'a'..='z' | 'A'..='Z' | '0'..='9' | '-' => s.push(c),
            '?' => s.push_str("_p"),
            '!' => s.push_str("_x"),
            '>' => s.push_str("_gt"),
            '<' => s.push_str("_lt"),
            '=' => s.push_str("_eq"),
            '*' => s.push_str("_st"),
            '/' => s.push_str("_sl"),
            '+' => s.push_str("_pl"),
            '.' => s.push_str("_d"),
            _ => s.push_str(&format!("_{:x}", c as u32)),
        }
    }
    s
}

/// A linked schema on the actor side carries the same owner as in the package.
pub(crate) fn schema_value(e: &Form) -> Result<String, String> {
    type_value(e, &mut Vec::new())
}

/// The Granite fn giving a module's record its type id in the package's `$types`.
pub(crate) fn record_id_fn(module: &str, name: &str) -> String {
    format!("wisp-rec--{}--{}", mangle(module), mangle(name))
}

/// A Granite string literal holding `s`.
fn granite_string(s: &str) -> String {
    let mut out = String::from("\"");
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\t' => out.push_str("\\t"),
            '\r' => out.push_str("\\r"),
            '\0' => out.push_str("\\0"),
            c if (c as u32) < 0x20 => out.push_str(&format!("\\x{:02x}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

/// Granite source for a string of any bytes. A Granite literal holds only UTF-8, so each
/// byte that isn't is added on its own.
fn granite_bytes(bytes: &[u8]) -> String {
    let mut parts = Vec::new();
    for chunk in bytes.utf8_chunks() {
        parts.push(granite_string(chunk.valid()));
        parts.extend(
            chunk
                .invalid()
                .iter()
                .map(|b| format!("(byte->string {b})")),
        );
    }
    parts
        .into_iter()
        .reduce(|all, part| format!("(string-append {all} {part})"))
        .unwrap_or_else(|| "\"\"".into())
}

/// The runtime function a builtin has of its own (runtime.wisp), when it has one, as the
/// callee to apply to the argument list: the function, then any fixed arguments before the
/// list. Each is what `call-builtin` reaches for that name (the interpreter routes the name
/// there too, so the code and messages are the same), and calling it directly leaves
/// `call-builtin`'s dispatch, and every builtin the module doesn't name, out of the package.
fn direct_builtin(name: &str) -> Option<String> {
    let fixed = |f: &str| Some(format!("{f} {}", granite_string(name)));
    match name {
        "string-len" => Some("rt-string-len".into()),
        "string=?" => Some("rt-string-eq".into()),
        "string-ref" => Some("rt-string-ref".into()),
        "substring" => Some("rt-substring".into()),
        "string-append" => Some("rt-string-append".into()),
        "string-index" => Some("apply-string-index".into()),
        "bytes-slice" => Some("apply-bytes-slice".into()),
        "bytes-concat" => Some("apply-bytes-concat".into()),
        "list" => Some("rt-list".into()),
        "not" => Some("rt-not".into()),
        "car" => Some("rt-car".into()),
        "cdr" => Some("rt-cdr".into()),
        "cons" => Some("rt-cons".into()),
        "error" => Some("apply-error".into()),
        "error-text" => Some("apply-error-text".into()),
        "length" | "null?" => fixed("apply-list-query"),
        "+" | "-" | "*" | "/" | "=" | "<" | ">" | "<=" | ">=" => fixed("rt-binary"),
        "list-get" | "list-push" | "list-len" | "tuple" => fixed("apply-collection"),
        "s32" | "s64" | "f32" | "f64" | "u8" | "u16" | "u32" | "u64" | "i32.rem_s" => {
            fixed("apply-numeric-primitive")
        }
        _ => None,
    }
}

/// A host builtin's wrapper (the interpreter's own, rpc.wisp's apply-host-verb reaches the
/// same one) and the file beside runtime.wisp that holds it with its interface's imports.
/// A package that calls one includes that file, so its wasm imports are exactly the
/// interfaces it uses; every check the interpreter makes on the arguments runs in it too.
/// None of these opens a handle (a timer, a socket, a process, a channel, a monitor), which
/// a failed evaluation has to release: rpc.wisp's track-verb records those as the interpreter
/// calls them, and a package's calls don't pass through it. A verb that opens one can only
/// come here once what a package opens is released too (the test below names them).
fn host_builtin(name: &str) -> Option<(String, &'static str)> {
    let file = match name {
        "fs-read" | "fs-read-text" | "fs-exists" | "fs-list" | "fs-meta" | "fs-delete"
        | "fs-mkdir" | "fs-rmdir" | "fs-write" | "fs-append" | "fs-sync" | "fs-sync-dir"
        | "fs-rename" | "fs-write-durable" => "host-filesystem.wisp",
        "key-new" | "key-public" | "key-list" | "totp-check" | "sign" | "p256-key-new"
        | "p256-public" | "webpush-encrypt" | "x25519-key-new" | "x25519-public" | "seal"
        | "open" => "host-keys.wisp",
        "sha256" | "verify" | "scrypt-check" | "hmac-sha1" | "hmac-sha256" => "host-crypto.wisp",
        "msg-send" | "msg-request" => "host-messages.wisp",
        "now" => "host-timer.wisp",
        _ => return None,
    };
    let wrapper = match name {
        "now" => "apply-timer-now".to_string(),
        n => format!("apply-{n}"),
    };
    Some((wrapper, file))
}

/// A host wrapper called with `args`, if they fit in the memory limit written out
/// (args-fit?, marshal.wisp), as the interpreter calls it.
fn host_call(wrapper: &str, args: &str) -> String {
    format!(
        "(let (wisp-args {args}) (if (args-fit? wisp-args) ({wrapper} wisp-args) (limit-failure)))"
    )
}

/// The host files host_builtin draws on, beside runtime.wisp.
const HOST_FILES: [&str; 5] = [
    "host-filesystem.wisp",
    "host-keys.wisp",
    "host-crypto.wisp",
    "host-messages.wisp",
    "host-timer.wisp",
];

/// The records the host files declare (dir-entry, file-metadata): what their verbs answer.
/// Read from the files themselves, so a package knows them exactly as marshal registers them.
/// They are Granite, but Wisp's reader reads them: the two have one surface syntax.
fn host_records(runtime: &Path) -> Result<BTreeMap<String, (&'static str, Fields)>, String> {
    let mut out = BTreeMap::new();
    for file in HOST_FILES {
        let path = runtime.with_file_name(file);
        if !path.exists() {
            continue;
        }
        for form in read_forms(&path, runtime)? {
            let Some(f) = items(&form) else { continue };
            if f.first().and_then(sym) != Some("record") {
                continue;
            }
            let name = f.get(1).and_then(sym).ok_or("a host record needs a name")?;
            let mut fields = Vec::new();
            for field in &f[2..] {
                match items(field) {
                    Some([n, t]) => fields.push((sym(n).unwrap_or("").to_string(), t.clone())),
                    _ => return Err(format!("{file}: record {name}: fields are (name type)")),
                }
            }
            out.insert(name.to_string(), (file, fields));
        }
    }
    Ok(out)
}

/// A record's fields: each name and its type.
type Fields = Vec<(String, Form)>;

/// The Granite fn giving a host record its type id: the one marshal registered for it by
/// name, or entered on first use (marshal then finds it the same way).
fn host_record_id_fn(name: &str) -> String {
    format!("wisp-host-rec--{}", mangle(name))
}

/// A number literal as the runtime value the Wisp reader gives for it: a plain s32 directly,
/// anything else (a suffix, a float) through the runtime's own reader, read-number, so the
/// value (and any error) is the interpreter's.
fn number_literal(e: &Form) -> Option<String> {
    match e {
        Form::Int { value, ty, .. } => Some(match ty {
            NumberType::S32 if *value >= i32::MIN as i64 && *value <= i32::MAX as i64 => {
                format!("(integer {value})")
            }
            NumberType::S64 => format!("(read-number \"{value}s64\")"),
            NumberType::U64 => format!("(read-number \"{}u64\")", *value as u64),
            NumberType::U8 | NumberType::U16 | NumberType::U32 => {
                format!("(read-number \"{value}{}\")", ty.name())
            }
            _ => format!("(read-number \"{value}\")"),
        }),
        Form::Float { value, ty, .. } => {
            // `{:?}` gives "inf" and "NaN", which the reader reads only with a
            // suffix (`1.0e999` is inff64 interpreted): spell those its way
            let suffix = match (*ty == NumberType::F32, value.is_finite()) {
                (true, _) => "f32",
                (false, true) => "",
                (false, false) => "f64",
            };
            let text = if value.is_nan() {
                "nan".to_string()
            } else if value.is_infinite() {
                if *value < 0.0 { "-inf" } else { "inf" }.to_string()
            } else {
                format!("{value:?}")
            };
            Some(format!("(read-number \"{text}{suffix}\")"))
        }
        _ => None,
    }
}

/// The names a `match` pattern binds, in the order they are written, whatever their depth
/// (patterns.wisp's pattern-names). An error, in the interpreter's words, if it isn't a
/// pattern: `(case part ...)`, each part a name, `_`, which binds nothing, or a pattern.
fn pattern_names(pattern: &Form, out: &mut Vec<String>) -> Result<(), String> {
    let parts = items(pattern)
        .filter(|p| p.first().and_then(sym).is_some())
        .ok_or_else(|| format!("match expects a case pattern: {}", shown(pattern)))?;
    for part in &parts[1..] {
        if items(part).is_some() {
            pattern_names(part, out)?;
        } else if let Some(n) = sym(part) {
            if n != "_" {
                out.push(n.into());
            }
        } else {
            return Err(format!(
                "match expects a name or a pattern, not {}: {}",
                shown(part),
                shown(pattern)
            ));
        }
    }
    Ok(())
}

fn show_body(header: &str, body: &[Form]) -> String {
    format!(
        "({})",
        std::iter::once(header.to_string())
            .chain(body.iter().map(shown))
            .collect::<Vec<_>>()
            .join(" ")
    )
}

/// A form as source, for an error to name it.
fn shown(e: &Form) -> String {
    match e {
        Form::Sym(s)
        | Form::Home { name: s, .. }
        | Form::Private { name: s, .. }
        | Form::Local { name: s, .. } => s.clone(),
        Form::Int { value, .. } => value.to_string(),
        Form::Float { value, .. } => format!("{value:?}"),
        Form::Str(s) => granite_string(s),
        Form::Bytes(b) => granite_string(&String::from_utf8_lossy(b)),
        Form::Control(node) => match node {
            Control::If { test, yes, no } => {
                format!("(if {} {} {})", shown(test), shown(yes), shown(no))
            }
            Control::Begin(body) => show_body("begin", body),
            Control::Lambda { params, body } => {
                let names = params
                    .iter()
                    .map(|p| p.name.as_str())
                    .collect::<Vec<_>>()
                    .join(" ");
                show_body(&format!("lambda ({names})"), body)
            }
            Control::Let { bindings, body } => {
                let pairs = bindings
                    .iter()
                    .map(|entry| {
                        let ty = entry
                            .annotation
                            .as_ref()
                            .map(|t| format!(" : {}", shown(t)))
                            .unwrap_or_default();
                        format!("({}{} {})", entry.slot.name, ty, shown(&entry.initializer))
                    })
                    .collect::<Vec<_>>()
                    .join(" ");
                show_body(&format!("let ({pairs})"), body)
            }
            Control::Match { subject, arms } => {
                let cases = arms
                    .iter()
                    .map(|arm| format!("({} {})", shown(&arm.pattern), shown(&arm.body)))
                    .collect::<Vec<_>>()
                    .join(" ");
                format!("(match {} {cases})", shown(subject))
            }
            Control::Cond { clauses, .. } => show_body("cond", &clauses[1..]),
            Control::Invalid(reason) => format!("#<invalid {reason}>"),
        },
        Form::List(v) => {
            format!("({})", v.iter().map(shown).collect::<Vec<_>>().join(" "))
        }
    }
}

/// The type a number literal takes from a field declared `t`: the numeric ones but s32.
fn literal_type(t: &Form) -> Option<NumberType> {
    Some(match sym(t)? {
        "s64" => NumberType::S64,
        "u8" => NumberType::U8,
        "u16" => NumberType::U16,
        "u32" => NumberType::U32,
        "u64" => NumberType::U64,
        "f32" => NumberType::F32,
        "f64" => NumberType::F64,
        _ => return None,
    })
}

/// A constructor's argument: an integer literal with no suffix takes its field's type `want`,
/// as the interpreter's operand-hint has it.
fn typed_literal(arg: &Form, want: Option<NumberType>) -> Form {
    match (arg, want) {
        (
            Form::Int {
                value,
                ty: NumberType::S32,
            },
            Some(ty),
        ) => match ty {
            NumberType::F32 | NumberType::F64 => Form::Float {
                value: *value as f64,
                ty,
            },
            // read-number would print a negative one as its bits
            NumberType::U64 if *value < 0 => arg.clone(),
            ty => Form::Int { value: *value, ty },
        },
        _ => arg.clone(),
    }
}

/// What a name at top level is.
#[derive(Clone)]
enum Global {
    /// `(define f (lambda (params) body))`: the Granite fn and its arity.
    Fn {
        granite: String,
        arity: usize,
        adapter: usize,
    },
    /// Any other define: a nullary Granite fn giving its value.
    Value { granite: String },
    /// A record's constructor: the record's name, its type-id fn and its field types (as a
    /// runtime list of type values).
    Ctor {
        name: String,
        id: String,
        types: String,
        /// each field's type, if it is one a number literal can take
        literals: Vec<Option<NumberType>>,
    },
    /// A record's field accessor `NAME.field`.
    Field {
        name: String,
        id: String,
        index: usize,
    },
}

/// How a local name is reached in the emitted code.
#[derive(Clone)]
struct Local {
    name: String,
    expr: String,
}

const SPECIAL: &[&str] = &[
    "quote", "define", "and", "or", "cond", "ok", "err", "list-new",
];

/// The session's other forms, which compiled code can't use inside a define.
const SESSION_FORMS: &[&str] = &[
    "some",
    "none",
    "global",
    "global.get",
    "global.set",
    "module",
    "provide",
    "require",
    "reload",
    "trait",
    "derive",
    "instance",
    "fn",
    "record",
    "variant",
    "export",
    "include",
];

/// What the reader gives for `x ,x ,@x #'x #`x #,x and #,@x.
const TEMPLATES: &[&str] = &[
    "quasiquote",
    "unquote",
    "unquote-splice",
    "syntax",
    "quasisyntax",
    "unsyntax",
    "unsyntax-splice",
];

type TypeScope = BTreeMap<String, (String, String)>;

/// In a type position Home is the canonical declaration after linking.
/// The head of a compound type is syntax, never a record reference.
fn resolve_type<'a>(
    t: &Form,
    current: &str,
    scope: &impl Fn(&str) -> Option<&'a TypeScope>,
) -> Form {
    if let Form::List(parts) = t {
        let mut parts = parts.clone();
        for part in parts.iter_mut().skip(1) {
            *part = resolve_type(part, current, scope);
        }
        return Form::List(parts);
    }
    let home = match t {
        Form::Home { module, .. } => module.as_str(),
        _ => current,
    };
    if let Some((module, name)) = sym(t).and_then(|n| scope(home)?.get(n)) {
        return Form::Home {
            name: name.clone(),
            module: module.clone(),
        };
    }
    match t {
        Form::Home { name, .. } => Form::Sym(name.clone()),
        _ => t.clone(),
    }
}

fn type_value(t: &Form, ids: &mut Vec<String>) -> Result<String, String> {
    match t {
        Form::Home { name, module } => {
            ids.push(record_id_fn(module, name));
            Ok(format!(
                "(nominal-reference {} {})",
                granite_string(name),
                granite_string(module)
            ))
        }
        Form::List(parts) => {
            let values = parts
                .iter()
                .map(|p| type_value(p, ids))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(format!("(sequence {})", Emitter::list_of(&values)))
        }
        _ => Emitter::quote(t),
    }
}

/// A linked record has a Home. Check remaining bare names recursively,
/// including contract arguments and nested collection element types.
fn check_ambiguity(t: &Form, scope: &TypeScope) -> Result<(), String> {
    match t {
        Form::List(parts) => {
            for part in parts.iter().skip(1) {
                check_ambiguity(part, scope)?;
            }
        }
        Form::Sym(name) if !scope.contains_key(name) => {
            let candidates: Vec<_> = scope.iter().filter(|(_, (_, n))| n == name).collect();
            if let Some((_, first)) = candidates.first()
                && candidates.iter().any(|(_, target)| target != first)
            {
                let aliases = candidates
                    .iter()
                    .map(|(alias, _)| alias.as_str())
                    .collect::<Vec<_>>();
                return Err(format!("{name} is ambiguous: use {}", aliases.join(" or ")));
            }
        }
        _ => {}
    }
    Ok(())
}

fn check_type(t: &Form) -> Result<(), String> {
    match t {
        Form::Home { .. } => Ok(()),
        Form::Sym(s) => {
            let base = [
                "s32", "s64", "f32", "f64", "u8", "u16", "u32", "u64", "bool", "string", "unit",
            ];
            if base.contains(&s.as_str()) {
                Ok(())
            } else {
                Err(format!("type {s} isn't in the compiled subset"))
            }
        }
        Form::List(v) => match (v.first().and_then(sym), v.len()) {
            (Some("list" | "option"), 2) => check_type(&v[1]),
            (Some("result"), 3) => {
                check_type(&v[1])?;
                check_type(&v[2])
            }
            _ => Err(format!("type {t:?} isn't in the compiled subset")),
        },
        _ => Err(format!("type {t:?} isn't in the compiled subset")),
    }
}

struct Emitter {
    conditional: bool,
    definition: String,
    /// per module name: its top-level names
    globals: BTreeMap<String, BTreeMap<String, Global>>,
    /// per module name: the names visible from the modules it requires, as it imports them
    imports: BTreeMap<String, BTreeMap<String, Global>>,
    /// lifted lambdas and adapters: (id, Granite fn source)
    lifted: Vec<String>,
    records: BTreeMap<String, TypeScope>,
    /// the builtin names the program uses as values, which `wisp-builtin` calls
    builtin_values: BTreeSet<String>,
    /// the runtime (runtime.wisp), whose reader knows the builtins (check_builtin)
    runtime: PathBuf,
    /// the host files (host_builtin) the program's host calls need
    host_files: BTreeSet<&'static str>,
    /// the host files' records (host_records), and those the program names
    host_records: BTreeMap<String, (&'static str, Fields)>,
    used_host_records: BTreeSet<String>,
    next_id: usize,
    next_var: usize,
    module: String,
}

impl Emitter {
    fn fresh(&mut self, base: &str) -> String {
        self.next_var += 1;
        format!("v{}-{}", self.next_var, mangle(base))
    }

    fn lookup_global(&self, name: &str, home: Option<&str>) -> Option<Global> {
        self.globals
            .get(home.unwrap_or(&self.module))
            .and_then(|g| g.get(name))
            .or_else(|| {
                self.imports
                    .get(home.unwrap_or(&self.module))
                    .and_then(|g| g.get(name))
            })
            .cloned()
    }

    /// A host record's constructor or accessor (`dir-entry`, `dir-entry.name`), for a name
    /// no module defines: the record's file is included and its id fn emitted.
    fn host_record_global(&mut self, name: &str) -> Option<Global> {
        let (rname, field) = match self.host_records.get(name) {
            Some(_) => (name.to_string(), None),
            None => {
                let (r, f) = name.rsplit_once('.')?;
                (r.to_string(), Some(f.to_string()))
            }
        };
        let (file, fields) = self.host_records.get(&rname)?.clone();
        let g = match field {
            None => {
                let types: Result<Vec<String>, String> =
                    fields.iter().map(|(_, t)| Emitter::quote(t)).collect();
                Global::Ctor {
                    name: rname.clone(),
                    id: host_record_id_fn(&rname),
                    types: Emitter::list_of(&types.ok()?),
                    literals: fields.iter().map(|(_, t)| literal_type(t)).collect(),
                }
            }
            Some(f) => Global::Field {
                name: rname.clone(),
                id: host_record_id_fn(&rname),
                index: fields.iter().position(|(n, _)| *n == f)?,
            },
        };
        self.host_files.insert(file);
        self.used_host_records.insert(rname);
        Some(g)
    }

    /// A list<value> of already-emitted value expressions.
    fn list_of(exprs: &[String]) -> String {
        let mut s = String::from("(list-new value)");
        for e in exprs {
            s = format!("(list-push {s} {e})");
        }
        s
    }

    /// Evaluate `args` left to right, returning the first failure, then `k` with the
    /// names they were bound to.
    fn with_args(
        &mut self,
        args: &[Form],
        locals: &[Local],
        k: impl FnOnce(&mut Self, Vec<String>) -> String,
    ) -> Result<String, String> {
        let mut names = Vec::new();
        let mut binds = Vec::new();
        for a in args {
            let n = self.fresh("arg");
            binds.push((n.clone(), self.expr(a, locals)?));
            names.push(n);
        }
        let mut body = k(self, names);
        for (n, e) in binds.into_iter().rev() {
            body = format!("(let ({n} {e}) (if (failed? {n}) {n} {body}))");
        }
        Ok(body)
    }

    fn body(&mut self, forms: &[Form], locals: &[Local]) -> Result<String, String> {
        // the interpreter's implicit begin: each form in turn, the last one's value; a
        // failure in an earlier form stops there
        match forms {
            [] => Ok("(nil)".into()),
            [last] => self.expr(last, locals),
            [first, rest @ ..] => {
                let n = self.fresh("seq");
                let f = self.expr(first, locals)?;
                let r = self.body(rest, locals)?;
                Ok(format!("(let ({n} {f}) (if (failed? {n}) {n} {r}))"))
            }
        }
    }

    fn quote(e: &Form) -> Result<String, String> {
        if let Some(n) = number_literal(e) {
            return Ok(n);
        }
        Ok(match e {
            Form::Home { name, .. } | Form::Private { name, .. } | Form::Local { name, .. } => {
                format!("(symbol {})", granite_string(name))
            }
            Form::Sym(s) => match s.as_str() {
                "true" | "#t" => "(boolean 1)".into(),
                "false" | "#f" => "(boolean 0)".into(),
                _ => format!("(symbol {})", granite_string(s)),
            },
            Form::Int { value, .. } => format!("(integer {value})"),
            Form::Str(s) => format!("(text {})", granite_string(s)),
            Form::Bytes(b) => format!("(text {})", granite_bytes(b)),
            Form::List(v) => {
                let parts: Result<Vec<_>, _> = v.iter().map(Self::quote).collect();
                format!("(sequence {})", Self::list_of(&parts?))
            }
            other => return Err(format!("quote: {other:?} isn't in the compiled subset")),
        })
    }

    fn expr(&mut self, e: &Form, locals: &[Local]) -> Result<String, String> {
        if let Some(n) = number_literal(e) {
            return Ok(n);
        }
        match e {
            Form::Str(s) => Ok(format!("(text {})", granite_string(s))),
            Form::Bytes(b) => Ok(format!("(text {})", granite_bytes(b))),
            Form::Local { name, key } => locals
                .iter()
                .rev()
                .find(|l| &l.name == key)
                .map(|l| l.expr.clone())
                .ok_or_else(|| format!("missing lexical slot for {name}")),
            Form::Sym(s) | Form::Private { key: s, .. } => self.global_value(s, None),
            Form::Home { name, module } => self.global_value(name, Some(module)),
            Form::List(v) if v.is_empty() => Err("() can't be evaluated".into()),
            Form::Control(node) => self.control(node, locals),
            Form::List(v) => self.form(v, locals),
            other => Err(format!("{other:?} isn't in the compiled subset")),
        }
    }

    /// Refuse a name that is no local, define or import, unless it is a builtin that
    /// compiled code can call.
    fn check_builtin(&self, name: &str) -> Result<(), String> {
        if direct_builtin(name).is_some() || host_builtin(name).is_some() {
            return Ok(());
        }
        check_builtin(name, &self.runtime)
    }

    fn global_value(&mut self, s: &str, home: Option<&str>) -> Result<String, String> {
        match s {
            "true" | "#t" => return Ok("(boolean 1)".into()),
            "false" | "#f" => return Ok("(boolean 0)".into()),
            _ => {}
        }
        let found = match self.lookup_global(s, home) {
            Some(g) => Some(g),
            None => self.host_record_global(s),
        };
        Ok(match found {
            Some(Global::Value { granite }) => format!("({granite})"),
            Some(Global::Fn { adapter, .. }) => {
                format!(
                    "(closure (list-new parameter) (compiled-entry {adapter} (list-new value)) (list-new binding) \"#compiled\")"
                )
            }
            Some(Global::Ctor {
                name, id, types, ..
            }) => {
                let n = granite_string(&name);
                format!("(constructor {n} ({id}) {n} {types})")
            }
            Some(Global::Field { name, id, index }) => {
                format!("(field-reader {} ({id}) {index})", granite_string(&name))
            }
            None if s == "nil" => "(nil)".into(),
            None => {
                self.check_builtin(s)?;
                self.builtin_values.insert(s.to_string());
                format!("(builtin {})", granite_string(s))
            }
        })
    }

    fn form(&mut self, v: &[Form], locals: &[Local]) -> Result<String, String> {
        if let [_, colon, _] = v
            && sym(colon) == Some(":")
        {
            let form = v.iter().map(shown).collect::<Vec<_>>().join(" ");
            return Err(format!("({form}) isn't in the compiled subset"));
        }
        if let Form::Sym(head) | Form::Home { name: head, .. } | Form::Private { key: head, .. } =
            &v[0]
        {
            let home = match &v[0] {
                Form::Home { module, .. } => Some(module.as_str()),
                _ => None,
            };
            let h = head.as_str();
            let resolved = self.lookup_global(h, home);
            if SPECIAL.contains(&h) && !(matches!(h, "and" | "or" | "cond") && resolved.is_some()) {
                return self.special(h, v, locals);
            }
            let found = match resolved {
                Some(g) => Some(g),
                None => self.host_record_global(h),
            };
            if let Some(g) = found {
                match g {
                    Global::Fn { granite, arity, .. } => {
                        if v.len() - 1 != arity {
                            return Ok("(failure \"wrong number of arguments\")".into());
                        }
                        return self.with_args(&v[1..], locals, |_, names| {
                            format!("({granite} {})", names.join(" "))
                        });
                    }
                    Global::Ctor {
                        name,
                        id,
                        types,
                        literals,
                    } => {
                        let n = granite_string(&name);
                        let args: Vec<Form> = v[1..]
                            .iter()
                            .enumerate()
                            .map(|(i, a)| typed_literal(a, literals.get(i).cloned().flatten()))
                            .collect();
                        return self.with_args(&args, locals, |_, names| {
                            format!(
                                "(apply-constructor {n} ({id}) {n} {types} {})",
                                Self::list_of(&names)
                            )
                        });
                    }
                    Global::Field { name, id, index } => {
                        let n = granite_string(&name);
                        return self.with_args(&v[1..], locals, |_, names| {
                            format!("(apply-field {n} ({id}) {index} {})", Self::list_of(&names))
                        });
                    }
                    Global::Value { .. } => {}
                }
            } else if TEMPLATES.contains(&h) || SESSION_FORMS.contains(&h) {
                return Err(format!("{h} isn't in the compiled subset"));
            } else if h != "nil" {
                // not a local, not a define: a builtin. One with its own runtime function
                // is called directly (the interpreter routes its name there too, so the
                // code and messages are the same); any other goes by name.
                if let Some((wrapper, file)) = host_builtin(h) {
                    self.host_files.insert(file);
                    return self.with_args(&v[1..], locals, move |_, names| {
                        host_call(&wrapper, &Self::list_of(&names))
                    });
                }
                // An unsuffixed literal takes an unsigned cast's type, and must fit it, as
                // in the interpreter; any other argument keeps its low bits.
                if let ("u8" | "u16" | "u32" | "u64", [_, Form::Int { value, ty, .. }]) = (h, v)
                    && *ty == NumberType::S32
                {
                    return Ok(format!(
                        "(resolve-integer {value}s64 {})",
                        granite_string(h)
                    ));
                }
                if let Some(direct) = direct_builtin(h) {
                    return self.with_args(&v[1..], locals, move |_, names| {
                        format!("({direct} {})", Self::list_of(&names))
                    });
                }
                self.check_builtin(h)?;
                let name = granite_string(h);
                return self.with_args(&v[1..], locals, |_, names| {
                    format!("(call-builtin {name} {})", Self::list_of(&names))
                });
            }
        }
        // a value in call position (a local, a define's value, a computed callee)
        let callee = self.fresh("callee");
        let callee_expr = self.expr(&v[0], locals)?;
        let call = self.with_args(&v[1..], locals, |_, names| {
            format!("(wisp-call {callee} {})", Self::list_of(&names))
        })?;
        Ok(format!(
            "(let ({callee} {callee_expr}) (if (failed? {callee}) {callee} {call}))"
        ))
    }

    // Conditional operands can remain dormant. Always surface their
    // diagnostics, but let evaluation decide whether to deliver a failure.
    fn conditional<T>(
        &mut self,
        emit: impl FnOnce(&mut Self) -> Result<T, String>,
    ) -> Result<T, String> {
        let outer = std::mem::replace(&mut self.conditional, true);
        let result = emit(self);
        self.conditional = outer;
        result
    }

    // Selection and capture analysis must use the same linked binding.
    fn cond_view<'a>(&self, clauses: &'a [Form], call: &'a [Form]) -> &'a [Form] {
        let target = match &call[0] {
            Form::Home { name, module } => self.lookup_global(name, Some(module)),
            Form::Private { key, .. } => self.lookup_global(key, None),
            Form::Sym(name) => self.lookup_global(name, None),
            _ => return call,
        };
        if target.is_some() { call } else { clauses }
    }

    fn control(&mut self, node: &Control, locals: &[Local]) -> Result<String, String> {
        match node {
            Control::Cond { clauses, call } => self.form(self.cond_view(clauses, call), locals),
            Control::Invalid(reason) if !self.conditional => Err(reason.clone()),
            Control::Invalid(reason) => {
                eprintln!("warning: {}.{}: {reason}", self.module, self.definition);
                Ok(format!("(failure {})", granite_string(reason)))
            }
            Control::If { test, yes, no } => {
                let c = self.fresh("cond");
                let ce = self.expr(test, locals)?;
                let t = self.conditional(|em| em.expr(yes, locals))?;
                let f = self.conditional(|em| em.expr(no, locals))?;
                Ok(format!(
                    "(let ({c} {ce}) (if (failed? {c}) {c} (if (truthy? {c}) {t} {f})))"
                ))
            }
            Control::Begin(body) => self.body(body, locals),
            Control::Let { bindings, body } => {
                // every value is compiled outside the let: no binding sees another
                let mut inner = locals.to_vec();
                let mut values = vec![];
                for entry in bindings {
                    if entry.annotation.is_some() {
                        return Err("typed let isn't in the compiled subset".into());
                    }
                    let value = &entry.initializer;
                    let name = entry.slot.key.as_str();
                    let n = self.fresh(name);
                    values.push((n.clone(), self.expr(value, locals)?));
                    inner.push(Local {
                        name: name.into(),
                        expr: n,
                    });
                }
                let body = self.body(body, &inner)?;
                Ok(values.into_iter().rev().fold(body, |body, (n, ve)| {
                    format!("(let ({n} {ve}) (if (failed? {n}) {n} {body}))")
                }))
            }
            Control::Lambda { params, body } => self.lambda(params, body, locals),
            Control::Match { subject, arms } => self.matching(subject, arms, locals),
        }
    }

    fn special(&mut self, h: &str, v: &[Form], locals: &[Local]) -> Result<String, String> {
        match h {
            "quote" => match v {
                [_, q] => Self::quote(q),
                _ => Err("quote takes one form".into()),
            },
            "and" | "or" => {
                if v.len() == 1 {
                    return Ok(format!("(boolean {})", if h == "and" { 1 } else { 0 }));
                }
                self.and_or(h == "and", &v[1..], locals)
            }
            "cond" => self.cond(&v[1..], locals),
            "define" => Err("define is only supported at top level".into()),
            "ok" | "err" => {
                // (ok e) / (err e): the payload's type inferred, the other side (tuple), as
                // the interpreter's eval-inferred-payload
                if v.len() != 2 {
                    return Err(format!(
                        "({h} T E e) isn't in the compiled subset; ({h} e) is"
                    ));
                }
                let n = granite_string(h);
                let ok = h == "ok";
                self.with_args(&v[1..], locals, |_, names| {
                    let p = &names[0];
                    let other = "(sequence (list-push (list-new value) (symbol \"tuple\")))";
                    let ty = if ok {
                        format!("(result-type (inferred-type {p}) {other})")
                    } else {
                        format!("(result-type {other} (inferred-type {p}))")
                    };
                    format!("(compound {ty} {n} (list-push (list-new value) {p}))")
                })
            }
            "list-new" => {
                if v.len() != 2 {
                    return Ok("(failure \"wrong number of constructor arguments\")".into());
                }
                let resolved = resolve_type(&v[1], &self.module, &|m| self.records.get(m));
                if let Some(scope) = self.records.get(&self.module) {
                    check_ambiguity(&resolved, scope)?;
                }
                check_type(&resolved)?;
                let mut ids = Vec::new();
                let t = type_value(&resolved, &mut ids)?;
                let mut out = format!(
                    "(if (i32.eq (known-type? {t} \"\") 0) (failure \"unsupported element or payload type\") (typed-list {t} (list-new value)))"
                );
                // a record enters the runtime's types on first use (record_id_fn), and
                // known-type? looks there: so enter each record the type names first, or a
                // (list-new seen-entry) before any seen-entry is made fails (the interpreter
                // declares a module's records as it loads it)
                for id in ids.iter().rev() {
                    out = format!("(if (i32.lt_s ({id}) 0) (failure \"no record type\") {out})");
                }
                Ok(out)
            }
            _ => unreachable!(),
        }
    }

    /// `(match e (pattern body) ...)` over a result, option, variant or record, as the
    /// interpreter's eval-match, by the same functions (patterns.wisp): the patterns checked
    /// against the value first, then the first arm whose pattern matches.
    fn matching(
        &mut self,
        subject: &Form,
        cases: &[MatchArm],
        locals: &[Local],
    ) -> Result<String, String> {
        let mut arms = Vec::new();
        for MatchArm { pattern, body } in cases {
            let mut names = Vec::new();
            pattern_names(pattern, &mut names)?;
            if (1..names.len()).any(|i| names[..i].contains(&names[i])) {
                return Err(format!("duplicate binding in match: {}", shown(pattern)));
            }
            arms.push((Self::quote(pattern)?, names, body));
        }
        let m = self.fresh("match");
        let cases = self.fresh("cases");
        let patterns = self.fresh("patterns");
        let problem = self.fresh("arms");
        let fields = self.fresh("fields");
        let scrutinee = self.expr(subject, locals)?;
        let mut chosen = String::from("(failure \"no matching variant case\")");
        for (at, (_, names, body)) in arms.iter().enumerate().rev() {
            let mut inner = locals.to_vec();
            for (i, name) in names.iter().enumerate() {
                inner.push(Local {
                    name: name.clone(),
                    expr: format!("(list-get {fields} {i})"),
                });
            }
            let b = self.conditional(|em| em.expr(body, &inner))?;
            chosen = format!(
                "(if (pattern-matches? (list-get {patterns} {at}) {m})\n  (let ({fields} (pattern-values (list-get {patterns} {at}) {m})) {b})\n  {chosen})"
            );
        }
        let quoted: Vec<String> = arms.into_iter().map(|(q, ..)| q).collect();
        Ok(format!(
            "(let ({m} {scrutinee}) (if (failed? {m}) {m}\n  (let ({cases} (match-cases {m})) (if (failed? {cases}) {cases}\n    (let ({patterns} {all}) (let ({problem} (patterns-problem {patterns} 0 {m} (items-of {cases}))) (if (failed? {problem}) {problem}\n      {chosen})))))))",
            all = Self::list_of(&quoted)
        ))
    }

    fn and_or(&mut self, conj: bool, ops: &[Form], locals: &[Local]) -> Result<String, String> {
        let [first, rest @ ..] = ops else {
            unreachable!()
        };
        if rest.is_empty() {
            return self.expr(first, locals);
        }
        let n = self.fresh("logic");
        let fe = self.expr(first, locals)?;
        let more = self.conditional(|em| em.and_or(conj, rest, locals))?;
        let (on_true, on_false) = if conj {
            (more, n.clone())
        } else {
            (n.clone(), more)
        };
        Ok(format!(
            "(let ({n} {fe}) (if (failed? {n}) {n} (if (truthy? {n}) {on_true} {on_false})))"
        ))
    }

    fn cond(&mut self, clauses: &[Form], locals: &[Local]) -> Result<String, String> {
        let Some((clause, rest)) = clauses.split_first() else {
            return Ok("(nil)".into());
        };
        let parts = items(clause)
            .filter(|p| !p.is_empty())
            .ok_or("cond expects clauses like (test body ...)")?;
        if sym(&parts[0]) == Some("else") {
            if !rest.is_empty() {
                return Ok("(failure \"cond else must be the last clause\")".into());
            }
            return self.body(&parts[1..], locals);
        }
        let n = self.fresh("test");
        let te = self.expr(&parts[0], locals)?;
        let then = if parts.len() == 1 {
            n.clone()
        } else {
            self.conditional(|em| em.body(&parts[1..], locals))?
        };
        let otherwise = self.conditional(|em| em.cond(rest, locals))?;
        Ok(format!(
            "(let ({n} {te}) (if (failed? {n}) {n} (if (truthy? {n}) {then} {otherwise})))"
        ))
    }

    /// Inner binders always have higher slots than the enclosing scope.
    /// Select captures in first-use order without reconstructing scopes.
    fn captures(&self, e: &Form, locals: &[Local], out: &mut Vec<Local>) {
        match e {
            Form::Local { key, .. } if !out.iter().any(|l| &l.name == key) => {
                if let Some(local) = locals.iter().find(|l| &l.name == key) {
                    out.push(local.clone());
                }
            }
            Form::Control(node) => {
                let mut visit = |x: &Form| self.captures(x, locals, out);
                match node {
                    Control::If { test, yes, no } => {
                        visit(test);
                        visit(yes);
                        visit(no);
                    }
                    Control::Begin(body) | Control::Lambda { body, .. } => {
                        body.iter().for_each(visit)
                    }
                    Control::Let { bindings, body } => {
                        for entry in bindings {
                            visit(&entry.initializer);
                        }
                        body.iter().for_each(visit);
                    }
                    Control::Match { subject, arms } => {
                        visit(subject);
                        for arm in arms {
                            visit(&arm.body);
                        }
                    }
                    Control::Cond { clauses, call } => {
                        self.cond_view(clauses, call).iter().for_each(visit)
                    }
                    Control::Invalid(_) => {}
                }
            }
            Form::List(xs) => xs.iter().for_each(|x| self.captures(x, locals, out)),
            _ => {}
        }
    }

    /// A lambda as a value: lift its body into `(fn wisp-lambda-ID ((cap) (args)) value)`,
    /// capturing the locals it uses.
    fn lambda(
        &mut self,
        params: &[Slot],
        body: &[Form],
        locals: &[Local],
    ) -> Result<String, String> {
        let params = parameter_slots(params);
        let mut captured = Vec::new();
        for f in body {
            self.captures(f, locals, &mut captured);
        }
        let id = self.lift(&params, &captured, body)?;
        let caps: Vec<String> = captured.iter().map(|l| l.expr.clone()).collect();
        Ok(format!(
            "(closure (list-new parameter) (compiled-entry {id} {}) (list-new binding) \"#compiled\")",
            Self::list_of(&caps)
        ))
    }

    /// Lift a function body: its captures are `cap`'s items in order, its parameters
    /// `args`'s. Returns its dispatch id.
    fn lift(
        &mut self,
        params: &[String],
        captured: &[Local],
        body: &[Form],
    ) -> Result<usize, String> {
        let id = self.next_id;
        self.next_id += 1;
        let mut inner: Vec<Local> = captured
            .iter()
            .enumerate()
            .map(|(i, l)| Local {
                name: l.name.clone(),
                expr: format!("(list-get cap {i})"),
            })
            .collect();
        for (i, p) in params.iter().enumerate() {
            inner.push(Local {
                name: p.clone(),
                expr: format!("(list-get args {i})"),
            });
        }
        let b = self.body(body, &inner)?;
        let n = params.len();
        self.lifted.push(format!(
            "(fn wisp-lambda-{id} ((cap (list value)) (args (list value))) value\n  (if (i32.ne (list-len args) {n}) (failure \"wrong number of arguments\")\n    (if (wisp-out-of-steps) (limit-failure)\n      {b})))"
        ));
        Ok(id)
    }
}

/// The emitted Granite program for `entry` and the modules it requires: the runtime, a
/// step budget, every module's functions, and the closure dispatcher. Exports are added by
/// the caller (contract-out's, or a test's).
pub(crate) fn emit_wisp(entry: &Path, roots: &[PathBuf], runtime: &Path) -> Result<String, String> {
    emit_wisp_shared(&load_modules(entry, roots, runtime)?, runtime, &[])
}

/// [`emit_wisp`], with the modules in `shared` (modules the entry requires, which the bundle
/// also loads interpreted) given exports of their own: their contracted provides, so
/// interpreted code calls this package's one copy of them and their state (one copy per
/// module; lux, ivo). Each must provide only contracted functions and its records: a value
/// would cross the contract as a copy, and its state would be doubled again.
pub(crate) fn emit_wisp_shared(
    modules: &[WispModule],
    runtime: &Path,
    shared: &[String],
) -> Result<String, String> {
    let entry_module = modules.last().ok_or("empty module graph")?;
    if let Some(name) = entry_module.macros.first() {
        return Err(format!(
            "{}: compiled modules cannot export macro {name}",
            entry_module.name
        ));
    }
    let entry = &entry_module.path;
    let mut em = Emitter {
        conditional: false,
        definition: String::new(),
        globals: BTreeMap::new(),
        imports: BTreeMap::new(),
        lifted: vec![],
        records: BTreeMap::new(),
        builtin_values: BTreeSet::new(),
        runtime: runtime.to_path_buf(),
        host_files: BTreeSet::new(),
        host_records: host_records(runtime)?,
        used_host_records: BTreeSet::new(),
        next_id: 0,
        next_var: 0,
        module: String::new(),
    };
    // every module's top-level names first, so order of defines doesn't matter
    let mut by_path: Vec<(String, Vec<String>, BTreeMap<String, Global>)> = vec![];
    for m in modules {
        let mut g = BTreeMap::new();
        for (name, value) in &m.defines {
            let granite = format!("w--{}--{}", mangle(&m.name), mangle(name));
            let lambda = match value {
                Form::Control(Control::Lambda { params, .. }) => Some(params),
                _ => None,
            };
            match lambda {
                Some(params) => {
                    let arity = params.len();
                    g.insert(
                        name.clone(),
                        Global::Fn {
                            granite,
                            arity,
                            adapter: usize::MAX,
                        },
                    );
                }
                None => {
                    g.insert(name.clone(), Global::Value { granite });
                }
            }
        }
        for (rname, fields) in &m.records {
            let id = record_id_fn(&m.name, rname);
            // Keep the hygienic key for lookup and the source name for
            // patterns, printed values and accessor errors.
            let label = m.record_labels.get(rname).unwrap_or(rname);
            let types: Result<Vec<String>, String> = fields
                .iter()
                .map(|(_, t)| type_value(t, &mut Vec::new()))
                .collect();
            g.insert(
                rname.clone(),
                Global::Ctor {
                    name: label.clone(),
                    id: id.clone(),
                    types: Emitter::list_of(&types?),
                    literals: fields.iter().map(|(_, t)| literal_type(t)).collect(),
                },
            );
            for (index, (fname, _)) in fields.iter().enumerate() {
                g.insert(
                    format!("{rname}.{fname}"),
                    Global::Field {
                        name: label.clone(),
                        id: id.clone(),
                        index,
                    },
                );
            }
        }
        by_path.push((m.name.clone(), m.provides.clone(), g));
    }
    for (name, _, g) in &by_path {
        em.globals.insert(name.clone(), g.clone());
    }
    // what each module sees from the modules it requires: the provides its import sets take,
    // by the names they take them as. Two provides under one name is the interpreter's error.
    // what each module provides: a name of its own or one it requires, and with a record's
    // constructor its accessors (the interpreter's provide-accessors)
    let mut provided: BTreeMap<String, BTreeMap<String, Global>> = BTreeMap::new();
    for m in modules {
        let mut seen: BTreeMap<String, Global> = BTreeMap::new();
        for r in &m.requires {
            let dep = &modules[r.module];
            let provides = provided
                .get(&dep.name)
                .ok_or_else(|| format!("module dependency cycle: {}", dep.name))?;
            for (local, p) in &r.names {
                if !dep.macros.contains(p) {
                    let value = provides.get(p).ok_or_else(|| {
                        format!("module {} provides undefined name {p}", dep.name)
                    })?;
                    seen.insert(local.clone(), value.clone());
                }
            }
        }
        let own = &em.globals[&m.name];
        let mut out = BTreeMap::new();
        for p in &m.provides {
            let x = own
                .get(p)
                .or_else(|| seen.get(p))
                .ok_or_else(|| format!("module {} provides undefined name {p}", m.name))?;
            out.insert(p.clone(), x.clone());
        }
        provided.insert(m.name.clone(), out);
        em.imports.insert(m.name.clone(), seen);
    }
    for m in modules {
        for (rname, fields) in &m.records {
            for (fname, t) in fields {
                check_type(t)
                    .map_err(|e| format!("{}: record {rname}, field {fname}: {e}", m.name))?;
            }
        }
        em.records.insert(m.name.clone(), m.type_scope.clone());
    }
    // an adapter per top-level function, so it can be passed as a value
    let mut adapters = vec![];
    for m in modules {
        let names: Vec<(String, Global)> = em.globals[&m.name].clone().into_iter().collect();
        for (name, g) in names {
            if let Global::Fn { granite, arity, .. } = g {
                let id = em.next_id;
                em.next_id += 1;
                let args: Vec<String> =
                    (0..arity).map(|i| format!("(list-get args {i})")).collect();
                adapters.push(format!(
                    "(fn wisp-lambda-{id} ((cap (list value)) (args (list value))) value\n  (if (i32.ne (list-len args) {arity}) (failure \"wrong number of arguments\") ({granite} {})))",
                    args.join(" ")
                ));
                let entry = em.globals.get_mut(&m.name).unwrap().get_mut(&name).unwrap();
                *entry = Global::Fn {
                    granite,
                    arity,
                    adapter: id,
                };
            }
        }
    }
    // imports were copied before the adapter ids were set: refresh them
    for m in modules {
        let mut seen = em.imports[&m.name].clone();
        for (_, v) in seen.iter_mut() {
            if let Global::Fn { granite, .. } = v.clone() {
                for g in em.globals.values() {
                    for x in g.values() {
                        if let Global::Fn { granite: gg, .. } = x
                            && *gg == granite
                        {
                            *v = x.clone();
                        }
                    }
                }
            }
        }
        em.imports.insert(m.name.clone(), seen);
    }

    let mut out = format!(
        ";; Generated by wisp-compiler from {} (compiled Wisp, M2): do not edit.\n(include {})\n\n",
        entry.display(),
        granite_string(&runtime.display().to_string())
    );
    out.push_str(
        "; the runtime's tables, set up once by every export before it runs (the interpreter's\n; ensure-started)\n(global $wisp-started s32 mut 0)\n(fn wisp-start () s32\n  (if (global.get $wisp-started) 0\n    (begin\n      (global.set $types (list-new named-type))\n      (global.set $instances (list-new trait-implementation))\n      (global.set $wisp-started 1)\n      0)))\n\n; the step budget: an export sets it, every compiled function entry spends one, and\n; what the builtins copied since the last (runtime-support.wisp's take-copy-steps)\n(global $wisp-steps s32 mut 0)\n(fn wisp-out-of-steps () s32\n  (begin\n    (global.set $wisp-steps (i32.sub (global.get $wisp-steps) (take-copy-steps)))\n    (if (if (i32.le_s (global.get $wisp-steps) 0) 1 (heap-short? 0s64)) 1\n      (begin (global.set $wisp-steps (i32.sub (global.get $wisp-steps) 1)) 0))))\n\n",
    );
    // every value define, in module and source order (each module's start, wisp-init--<m>)
    let mut value_defines: Vec<(String, String)> = Vec::new();
    for m in modules {
        for (rname, fields) in &m.records {
            let id = record_id_fn(&m.name, rname);
            let mut schema = Vec::new();
            for (fname, t) in fields {
                schema.push(format!(
                    "(sequence (list-push (list-push (list-new value) (symbol {})) {}))",
                    granite_string(fname),
                    type_value(t, &mut Vec::new())?
                ));
            }
            out.push_str(&format!(
                "; record {rname}: its id in $types, entered on first use\n(global ${id} s32 mut -1)\n(fn {id} () s32\n  (if (i32.ge_s (global.get ${id}) 0) (global.get ${id})\n    (let (id (list-len (global.get $types)))\n      (begin\n        (global.set $types (list-push (global.get $types) (named-type {n} {label} {owner} id 0 {schema})))\n        (global.set ${id} id)\n        id))))\n\n",
                n = granite_string(rname),
                owner = granite_string(&m.name),
                label = granite_string(m.record_labels.get(rname).unwrap_or(rname)),
                schema = Emitter::list_of(&schema)
            ));
        }
    }
    for m in modules {
        em.module = m.name.clone();
        for (name, value) in &m.defines {
            em.definition = name.clone();
            let g = em.globals[&m.name][name].clone();
            match g {
                Global::Fn { granite, .. } => {
                    let Form::Control(Control::Lambda { params, body }) = value else {
                        unreachable!()
                    };
                    let params = parameter_slots(params);
                    let locals: Vec<Local> = params
                        .iter()
                        .map(|p| Local {
                            name: p.clone(),
                            expr: format!("p-{}", mangle(p)),
                        })
                        .collect();
                    let body = em
                        .body(body, &locals)
                        .map_err(|e| format!("{}.{}: {e}", m.name, name))?;
                    let ps: Vec<String> = params
                        .iter()
                        .map(|p| format!("(p-{} value)", mangle(p)))
                        .collect();
                    out.push_str(&format!(
                        "(fn {granite} ({}) value\n  (if (wisp-out-of-steps) (limit-failure)\n    {body}))\n\n",
                        ps.join(" ")
                    ));
                }
                Global::Value { granite } => {
                    let e = em
                        .expr(value, &[])
                        .map_err(|e| format!("{}.{}: {e}", m.name, name))?;
                    value_defines.push((granite.clone(), m.name.clone()));
                    // evaluated once, on first use, and kept: the interpreter evaluates a
                    // define once at load, so module state (a vector paths.wisp changes with
                    // vector-set!, say) is one value, not a fresh one each use
                    out.push_str(&format!(
                        "(global ${granite}-set s32 mut 0)\n(global ${granite}-value value mut 0)\n(fn {granite} () value\n  (if (global.get ${granite}-set) (global.get ${granite}-value)\n    (let (v {e})\n      (begin\n        (global.set ${granite}-value v)\n        (global.set ${granite}-set 1)\n        v))))\n\n"
                    ));
                }
                Global::Ctor { .. } | Global::Field { .. } => {
                    return Err(format!(
                        "{}: {name} names both a define and a record",
                        m.name
                    ));
                }
            }
        }
    }
    // each module's start: the starts of the modules it requires, then its own value defines
    // in source order, as the interpreter evaluates them when it loads the module, so a define
    // with an effect (an fs-mkdir, a key-new) runs, and in order (lux). Each is then kept (the
    // nullary fn above). An export calls its own module's start first, under its budget; the
    // first call does it, once. So a module's top level runs no earlier than the interpreter
    // would run it: a shared module's export (paths' field-dir-set!, called by the start file)
    // runs paths' start, not the store's, whose (fpath "ids") would lock the directory before
    // the start file sets it (ivo). Like a load, a start stops at the first define that fails,
    // and that failure is the module's for good: every export answers it (fail closed, as the
    // interpreter's require fails and nothing of the module runs; lux). The result reads as a
    // failure until the start finishes, so a trap partway (stack exhaustion, out of memory)
    // leaves it failed closed too (ivo).
    out.push_str(
        "; a define's failure, as the package's: the module it is in, and why\n(fn wisp-load-failed ((prefix string) (v value)) value\n  (value-case v ((failure why) (failure (string-append prefix why))) (else v)))\n\n",
    );
    for m in modules {
        let mut init = String::from("(nil)");
        for (g, _) in value_defines
            .iter()
            .rev()
            .filter(|(_, module)| *module == m.name)
        {
            let v = format!("v-{g}");
            // failed? and a helper, not value-case: a value-case's else stands for every
            // other case of value, so nesting the rest of the start under it copied it at
            // each level (the compile of a module with six defines took the compiler past 10 GB)
            init = format!(
                "(let ({v} ({g}))\n        (if (failed? {v}) (wisp-load-failed {} {v})\n          {init}))",
                granite_string(&format!("cannot load module {}: ", m.name))
            );
        }
        for r in m.requires.iter().rev() {
            let d = &modules[r.module];
            let id = contract::module_ident(&d.name);
            init = format!(
                "(let (r-{id} (wisp-init--{id}))\n        (if (failed? r-{id}) r-{id}\n          {init}))"
            );
        }
        let id = contract::module_ident(&m.name);
        out.push_str(&format!(
            "(global $wisp-inited--{id} s32 mut 0)\n(global $wisp-init-result--{id} value mut 0)\n(fn wisp-init--{id} () value\n  (if (global.get $wisp-inited--{id}) (global.get $wisp-init-result--{id})\n    (begin\n      (global.set $wisp-inited--{id} 1)\n      (global.set $wisp-init-result--{id} (failure \"package start did not finish\"))\n      (let (r {init})\n        (begin (global.set $wisp-init-result--{id} r) r)))))\n\n"
        ));
    }
    let mut all = adapters;
    all.append(&mut em.lifted);
    for f in &all {
        out.push_str(f);
        out.push_str("\n\n");
    }
    // the dispatcher, and calling any value
    let mut dispatch = String::from("(failure \"unknown compiled function\")");
    for id in (0..em.next_id).rev() {
        dispatch = format!("(if (i32.eq id {id}) (wisp-lambda-{id} cap args) {dispatch})");
    }
    out.push_str(&format!(
        "(fn wisp-dispatch ((id s32) (cap (list value)) (args (list value))) value\n  {dispatch})\n\n"
    ));
    // a builtin used as a value: only the names the program makes one of, each called as a
    // call naming it would be; call-builtin only for a name with no function of its own
    let mut fallback = "(failure (string-append \"unbound symbol: \" name))".to_string();
    if em
        .builtin_values
        .iter()
        .any(|n| direct_builtin(n).is_none() && host_builtin(n).is_none())
    {
        fallback = "(call-builtin name args)".into();
    }
    let mut builtins = fallback;
    for n in em.builtin_values.clone().iter().rev() {
        let call = match (host_builtin(n), direct_builtin(n)) {
            (Some((wrapper, file)), _) => {
                em.host_files.insert(file);
                host_call(&wrapper, "args")
            }
            (None, Some(direct)) => format!("({direct} args)"),
            (None, None) => "(call-builtin name args)".into(),
        };
        builtins = format!(
            "(if (string=? name {}) {call} {builtins})",
            granite_string(n)
        );
    }
    out.push_str(&format!(
        "(fn wisp-builtin ((name string) (args (list value))) value\n  {builtins})\n\n"
    ));
    out.push_str(
        "(fn wisp-call ((f value) (args (list value))) value\n  (value-case f\n    ((closure ignored-params body ignored-env home)\n      (match body\n        ((compiled-entry id cap) (wisp-dispatch id cap args))\n        ((ordinary expr) (failure \"value is not callable\"))\n        ((lowered node origin) (failure \"value is not callable\"))))\n    ((builtin name) (wisp-builtin name args))\n    ((constructor name id case-name types) (apply-constructor name id case-name types args))\n    ((field-reader name id index) (apply-field name id index args))\n    (else (failure \"value is not callable\"))))\n",
    );
    // the package's interface: the entry module's contracted provides, as typed exports, then
    // each shared module's
    let mut exported: Vec<&WispModule> = Vec::new();
    if let Some(entry_module) = modules.last().filter(|m| !m.contracts.is_empty()) {
        exported.push(entry_module);
    }
    for name in shared {
        let m = modules.iter().find(|m| &m.name == name).ok_or_else(|| {
            format!("shared module {name} isn't among the modules the entry requires")
        })?;
        m.check_exports()?;
        exported.push(m);
    }
    let mut declared_records = BTreeSet::new();
    for (k, entry_module) in exported.into_iter().enumerate() {
        out.push('\n');
        out.push_str(&if k == 0 {
            contract::steps_export(&entry_module.name)
        } else {
            contract::steps_export_shared(&entry_module.name)
        });
        out.push_str(&contract::start_export(&entry_module.name));
        let visible = visible_records(entry_module, modules);
        for line in
            contract::records_decl(&entry_module.name, &visible, &entry_module.contracts)?.lines()
        {
            if declared_records.insert(line.to_string()) {
                out.push_str(line);
                out.push('\n');
            }
        }
        for (name, contract) in &entry_module.contracts {
            let target = match em.globals[&entry_module.name].get(name) {
                Some(Global::Fn { granite, .. }) => granite.clone(),
                _ => {
                    return Err(format!(
                        "{}/{name}: a contracted provide must be a (define {name} (lambda ...)): a value would cross the contract as a copy",
                        entry_module.name
                    ));
                }
            };
            out.push('\n');
            out.push_str(&contract::contract_export(
                &entry_module.name,
                &visible,
                name,
                contract,
                &target,
            )?);
        }
    }
    // the host records the program names: the type marshal registered for the name, or entered here
    for rname in em.used_host_records.clone() {
        let (file, fields) = em.host_records[&rname].clone();
        let id = host_record_id_fn(&rname);
        let mut schema = Vec::new();
        for (fname, t) in &fields {
            schema.push(format!(
                "(sequence (list-push (list-push (list-new value) (symbol {})) {}))",
                granite_string(fname),
                Emitter::quote(t)?
            ));
        }
        out.push_str(&format!(
            "\n; host record {rname} ({file}): the id marshal registered for it by name, or entered here\n(global ${id} s32 mut -1)\n(fn {id} () s32\n  (if (i32.ge_s (global.get ${id}) 0) (global.get ${id})\n    (let (found (type-index {n}))\n      (let (id (if (i32.ge_s found 0) found (list-len (global.get $types))))\n        (begin\n          (if (i32.lt_s found 0)\n            (begin (global.set $types (list-push (global.get $types) (named-type {n} {n} \"\" id 0 {schema}))) 0)\n            0)\n          (global.set ${id} id)\n          id)))))\n",
            n = granite_string(&rname),
            schema = Emitter::list_of(&schema)
        ));
    }
    // host calls: the interpreter's own wrappers and marshal, and the files holding exactly
    // the interfaces the program calls (host_builtin), beside the runtime
    if !em.host_files.is_empty() {
        let dir = runtime.parent().unwrap_or(Path::new("."));
        let mut host = String::from(
            "; host calls (wisp-compiler's host_builtin): marshal, and the interfaces this package calls\n",
        );
        for f in ["marshal.wisp", "host-common.wisp"]
            .into_iter()
            .chain(em.host_files.iter().copied())
        {
            host.push_str(&format!(
                "(include {})\n",
                granite_string(&dir.join(f).display().to_string())
            ));
        }
        host.push_str("; a host's record needs no accessors here: compiled code reads fields its own way\n(fn record-arrived ((id s32)) value (nil))\n\n");
        let at = out.find("\n\n").map(|k| k + 2).unwrap_or(0);
        out.insert_str(at, &host);
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_loaded_graph_owns_its_modules_and_reports_cycles() {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        let runtime = root.join("../interpreter/runtime.wisp");
        let dir = root
            .join("target/graph-tests")
            .join(std::process::id().to_string());
        std::fs::create_dir_all(&dir).unwrap();
        let a = dir.join("a.wisp");
        let b = dir.join("b.wisp");
        std::fs::write(&a, r#"(module a (require b "./b.wisp") (define (f) (g)))"#).unwrap();
        std::fs::write(&b, r#"(module b (require a "./a.wisp"))"#).unwrap();
        let error = load_modules(&a, &[], &runtime).unwrap_err();
        assert!(error.starts_with("module dependency cycle:"), "{error}");
        assert!(
            error.contains("a.wisp ->") && error.contains("b.wisp ->") && error.ends_with("a.wisp"),
            "{error}"
        );
        std::fs::write(
            &b,
            "(module b (provide g) (define (g) 42)
            (define x (let (a 1) (begin a (if true a 0)))))",
        )
        .unwrap();
        let modules = load_modules(&a, &[], &runtime).unwrap();
        assert!(modules.iter().all(|m| !m.stateful()));
        std::fs::write(&b, "(module b (define x (if true 0 (hash-map))))").unwrap();
        assert!(load_modules(&b, &[], &runtime).unwrap()[0].stateful());
        std::fs::remove_dir_all(dir).unwrap();
        assert_eq!(modules.len(), 2);
        let source = emit_wisp_shared(&modules, &runtime, &[]).unwrap();
        assert!(source.contains("w--b--g"));
    }

    /// A failed evaluation releases what it opened (rpc.wisp's finish-evaluation), which it
    /// knows from track-verb. A package's host calls don't pass through that, so a compiled
    /// module may not have a verb that opens a handle until it does.
    #[test]
    fn a_compiled_module_has_no_verb_that_opens_a_handle() {
        let rpc = include_str!("../../interpreter/rpc.wisp");
        let opening: Vec<&str> = rpc
            .lines()
            .filter(|line| line.contains("(acquire-handle "))
            .filter_map(|line| line.split("(string=? verb \"").nth(1)?.split('"').next())
            .collect();
        assert!(opening.contains(&"tcp-connect"), "{opening:?}");
        for verb in opening {
            assert!(host_builtin(verb).is_none(), "{verb}");
        }
    }
}
