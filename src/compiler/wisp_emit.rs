//! Compiled Wisp (docs/changes/WISP-COMPILER.md, milestone M2): a Wisp module, and the
//! modules it requires, emitted as Granite source over the Wisp runtime
//! (wisp/interpreter/runtime.wisp), which Granite compiles to a Pack package.
//!
//! Every Wisp value is the runtime's `value`. A top-level `(define f (lambda ...))` becomes
//! a Granite fn; any other top-level define becomes a nullary fn giving its value, evaluated
//! once on first use and kept (the interpreter evaluates it once, at load).
//! A lambda used as a value becomes the runtime's closure variant with its body an
//! `(integer id)`, its captured values in its parameter slot and its home `#compiled`; a
//! generated dispatcher switches on the id (Granite has no indirect calls). A builtin is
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

use super::*;
use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};

/// One Wisp module: its name, what it provides (with any contract), what it requires, and
/// its top-level defines in order.
#[derive(Debug, Clone)]
pub(crate) struct WispModule {
    pub name: String,
    pub provides: Vec<String>,
    pub contracts: Vec<(String, SExpr)>,
    pub requires: Vec<Require>,
    pub defines: Vec<(String, SExpr)>,
    /// `(record NAME (field type) ...)`: the name and its fields, in order
    pub records: Vec<(String, Vec<(String, SExpr)>)>,
    /// the file it was read from
    pub path: PathBuf,
}

/// `(require SET "path")`: the file, and what it brings in from it.
#[derive(Debug, Clone)]
pub(crate) struct Require {
    pub path: PathBuf,
    pub set: ImportSet,
}

/// What a require names (wisp/interpreter/modules.wisp, "What a require brings in").
#[derive(Debug, Clone)]
pub(crate) enum ImportSet {
    /// `NAME`: everything the module provides
    All,
    /// `(only-in SET name ...)`
    Only(Box<ImportSet>, Vec<String>),
    /// `(prefix-in PREFIX SET)`
    Prefix(String, Box<ImportSet>),
}

impl ImportSet {
    fn parse(spec: &SExpr) -> Result<ImportSet, String> {
        if sym(spec).is_some() {
            return Ok(ImportSet::All);
        }
        let v = items(spec).unwrap_or(&[]);
        match (v.first().and_then(sym), v) {
            (Some("only-in"), [_, set, names @ ..]) => {
                let names = names
                    .iter()
                    .map(|n| sym(n).map(String::from))
                    .collect::<Option<Vec<_>>>()
                    .ok_or("only-in expects symbols after the module")?;
                Ok(ImportSet::Only(Box::new(Self::parse(set)?), names))
            }
            (Some("only-in"), _) => Err("only-in expects (only-in MODULE name ...)".into()),
            (Some("prefix-in"), [_, prefix, set]) => {
                let prefix = sym(prefix).ok_or("prefix-in expects a symbol prefix")?;
                Ok(ImportSet::Prefix(
                    prefix.to_string(),
                    Box::new(Self::parse(set)?),
                ))
            }
            (Some("prefix-in"), _) => Err("prefix-in expects (prefix-in PREFIX MODULE)".into()),
            _ => Err(
                "require expects a module name, (only-in MODULE name ...) or (prefix-in PREFIX MODULE)"
                    .into(),
            ),
        }
    }

    /// The names it brings in from `module`, which provides `provides`: each as the requirer
    /// sees it, then as the module provides it.
    fn names(&self, module: &str, provides: &[String]) -> Result<Vec<(String, String)>, String> {
        match self {
            ImportSet::All => Ok(provides.iter().map(|p| (p.clone(), p.clone())).collect()),
            ImportSet::Only(set, only) => {
                let names = set.names(module, provides)?;
                only.iter()
                    .map(|n| {
                        names
                            .iter()
                            .find(|(local, _)| local == n)
                            .cloned()
                            .ok_or_else(|| format!("only-in: module {module} does not provide {n}"))
                    })
                    .collect()
            }
            ImportSet::Prefix(prefix, set) => Ok(set
                .names(module, provides)?
                .into_iter()
                .map(|(local, p)| (format!("{prefix}{local}"), p))
                .collect()),
        }
    }
}

impl WispModule {
    /// Whether the module may keep state. Wisp has no set!, so state is a vector or map a
    /// top-level define holds (hash-map, make-vector, list->vector, vector-copy, ... or a
    /// helper that returns one). A module is stateless only if every top-level define is a
    /// lambda, or a literal, a name, or known-pure builtins and forms over those (stateless()
    /// below); anything else counts as stateful (lux, ivo). A false positive refuses a bundle
    /// by name; a false negative would run two copies of its state silently.
    pub fn stateful(&self) -> bool {
        self.defines.iter().any(|(_, v)| {
            items(v).and_then(|f| f.first()).and_then(sym) != Some("lambda") && !pure(v)
        })
    }

    /// Whether the interpreted code that requires this module, compiled, can be given
    /// everything it provides: contracted functions, and its own records with their
    /// accessors. Anything else would be an unbound symbol there, found only when the bundle
    /// runs, so it is refused as the bundle is built.
    pub fn check_exports(&self) -> Result<(), String> {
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
                (None, Some(v))
                    if items(v).and_then(|v| v.first()).and_then(sym) == Some("lambda") =>
                {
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
fn pure(e: &SExpr) -> bool {
    match e {
        SExpr::Int { .. } | SExpr::Float { .. } | SExpr::Str(..) | SExpr::Sym(..) => true,
        SExpr::List(v, _) => match v.first().and_then(sym) {
            Some("quote") => true,
            Some("if" | "begin" | "and" | "or" | "cond") => v[1..].iter().all(|x| match x {
                SExpr::List(c, _) if sym(&v[0]) == Some("cond") => c.iter().all(pure),
                x => pure(x),
            }),
            Some("let") => {
                let bindings = v.get(1).and_then(let_bindings);
                bindings.is_some_and(|b| b.iter().filter_map(|b| b.get(1)).all(pure))
                    && v[2..].iter().all(pure)
            }
            Some(h) if PURE_BUILTINS.contains(&h) => v[1..].iter().all(pure),
            _ => false,
        },
        _ => false,
    }
}

/// Read a Wisp source file into its top-level forms.
fn read_forms(path: &Path) -> Result<Vec<SExpr>, String> {
    let text = std::fs::read_to_string(path).map_err(|e| format!("{}: {e}", path.display()))?;
    let tokens = tokenize(&text);
    let mut forms = Vec::new();
    let mut pos = 0;
    while pos < tokens.len() {
        let (form, next) = parse_sexpr(&tokens, pos).map_err(|e| {
            let note = match e.message.as_str() {
                "unclosed parenthesis" => swallowed_define(&tokens, &e.span),
                _ => None,
            };
            match note {
                Some(note) => e.with_note(note),
                None => e,
            }
            .format(&text, &path.display().to_string())
        })?;
        if next <= pos {
            return Err(format!("{}: cannot read past token {pos}", path.display()));
        }
        forms.push(form);
        pos = next;
    }
    Ok(forms)
}

/// For the parenthesis at `open`, which is never closed: which form isn't. A `)` missing
/// from one form in a module leaves the module open; the first define inside a form that
/// can't hold one shows which form that is. The interpreter's reader says the same
/// (reader.wisp, find-swallowed).
fn swallowed_define(tokens: &[Token], open: &Span) -> Option<String> {
    let kind = |i: usize| tokens.get(i).map(|t| &t.kind);
    let is_open = |i: usize| matches!(kind(i), Some(TokenKind::LParen));
    let word = |i: usize| match kind(i) {
        Some(TokenKind::Symbol(s)) => s.as_str(),
        _ => "",
    };
    // "define f (line 3, column 3)"
    let words = |i: usize| {
        let name = word(i + 2 + usize::from(is_open(i + 2)));
        let space = if name.is_empty() { "" } else { " " };
        let Span { line, column, .. } = tokens[i].span;
        format!(
            "{}{space}{name} (line {line}, column {column})",
            word(i + 1)
        )
    };
    let start = tokens
        .iter()
        .position(|t| (t.span.line, t.span.column) == (open.line, open.column))?;
    let mut depth = 0;
    // the open form that a module or a begin holds, and the depth it is at
    let mut form: Option<(usize, usize)> = None;
    // the depth of the outermost list that only stands for code: quoted, or a macro's
    let mut data: Option<usize> = None;
    for i in start..tokens.len() {
        match tokens[i].kind {
            TokenKind::LParen => {
                let head = word(i + 1);
                let is_macro = matches!(head, "define-syntax" | "defmacro");
                let quoted = i > start
                    && match &tokens[i - 1].kind {
                        TokenKind::Quasiquote | TokenKind::SyntaxQuote | TokenKind::Quasisyntax => {
                            true
                        }
                        TokenKind::Symbol(s) => s == "'",
                        _ => false,
                    };
                if let (Some((outer, _)), None, false) = (form, data, quoted)
                    && (is_macro || head == "define")
                {
                    let note = || {
                        format!(
                            "{} is inside {}, so a ')' is missing between them",
                            words(i),
                            words(outer)
                        )
                    };
                    return (outer != start).then(note);
                }
                if data.is_none() && (is_macro || quoted || head == "quote") {
                    data = Some(depth);
                }
                if form.is_none() && (quoted || !matches!(head, "module" | "begin")) {
                    form = Some((i, depth));
                }
                depth += 1;
            }
            TokenKind::RParen => {
                depth = depth.checked_sub(1)?;
                form = form.filter(|(_, at)| depth > *at);
                data = data.filter(|at| depth > *at);
            }
            _ => {}
        }
    }
    None
}

fn sym(e: &SExpr) -> Option<&str> {
    match e {
        SExpr::Sym(s, _) => Some(s),
        _ => None,
    }
}

fn items(e: &SExpr) -> Option<&[SExpr]> {
    match e {
        SExpr::List(v, _) => Some(v),
        _ => None,
    }
}

/// A let's bindings, each a list like `(name value)`: one, as `(let (name value) ...)`,
/// or several, as `(let ((name value) ...) ...)` (the interpreter's let-list?). None if
/// they aren't lists.
fn let_bindings(e: &SExpr) -> Option<Vec<&[SExpr]>> {
    let pair = items(e)?;
    match pair.first() {
        Some(SExpr::List(..)) => pair.iter().map(items).collect(),
        Some(_) => Some(vec![pair]),
        None => Some(vec![]),
    }
}

/// Parse a module file: exactly one `(module NAME form ...)`.
pub(crate) fn read_module(path: &Path, roots: &[PathBuf]) -> Result<WispModule, String> {
    let forms = read_forms(path)?;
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
                let rel = match f.get(2) {
                    Some(SExpr::Str(s, _)) => s.clone(),
                    _ => {
                        return Err(format!(
                            "{}: require needs (require alias \"path\")",
                            m.name
                        ));
                    }
                };
                m.requires.push(Require {
                    path: resolve(path, &rel, roots)?,
                    set: ImportSet::parse(&f[1]).map_err(|e| format!("{}: {e}", m.name))?,
                });
            }
            Some("define") => {
                // (define (name param ...) body ...) is (define name (lambda (param ...) body ...))
                if let Some(SExpr::List(header, span)) = f.get(1) {
                    let n = header.first().and_then(sym).ok_or("define needs a name")?;
                    if f.len() < 3 {
                        return Err(format!("{}: define {n} needs a body", m.name));
                    }
                    let mut lambda = vec![
                        SExpr::Sym("lambda".into(), span.clone()),
                        SExpr::List(header[1..].to_vec(), span.clone()),
                    ];
                    lambda.extend_from_slice(&f[2..]);
                    m.defines
                        .push((n.to_string(), SExpr::List(lambda, span.clone())));
                    continue;
                }
                let n = f.get(1).and_then(sym).ok_or("define needs a name")?;
                let v = f.get(2).ok_or("define needs a value")?;
                if f.len() != 3 {
                    return Err(format!("{}: define expects name and expression", m.name));
                }
                m.defines.push((n.to_string(), v.clone()));
            }
            Some("record") => {
                let n = f.get(1).and_then(sym).ok_or("record needs a name")?;
                let mut fields: Vec<(String, SExpr)> = Vec::new();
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
                m.records.push((n.to_string(), fields));
            }
            // docs/proposals/WISP-MACRO-EXPORTS.md, brick D
            Some(head @ ("defmacro" | "define-syntax")) => {
                return Err(format!(
                    "{}: macros aren't in the compiled subset yet: ({head} {} ...)",
                    m.name,
                    f.get(1).and_then(sym).unwrap_or("")
                ));
            }
            other => {
                return Err(format!(
                    "{}: top-level form {other:?} isn't in the compiled subset",
                    m.name
                ));
            }
        }
    }
    Ok(m)
}

/// A record a module's contracts may name: the module that declares it, its name, its fields.
pub(crate) type VisibleRecord = (String, String, Fields);

/// The records `entry`'s contracts may name: its own, and each record a module it
/// requires provides, with the module that declares it (wisp_contract::Records).
pub(crate) fn visible_records(
    entry: &WispModule,
    roots: &[PathBuf],
) -> Result<Vec<VisibleRecord>, String> {
    let mut out: Vec<VisibleRecord> = entry
        .records
        .iter()
        .map(|(n, f)| (entry.name.clone(), n.clone(), f.clone()))
        .collect();
    for r in &entry.requires {
        let dep = read_module(&r.path, roots)?;
        for (n, f) in dep.records.iter().filter(|(n, _)| dep.provides.contains(n)) {
            if !out.iter().any(|(_, m, _)| m == n) {
                out.push((dep.name.clone(), n.clone(), f.clone()));
            }
        }
    }
    Ok(out)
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
pub(crate) fn load_modules(entry: &Path, roots: &[PathBuf]) -> Result<Vec<WispModule>, String> {
    fn visit(
        p: &Path,
        roots: &[PathBuf],
        seen: &mut BTreeSet<PathBuf>,
        out: &mut Vec<WispModule>,
    ) -> Result<(), String> {
        let key = std::fs::canonicalize(p).map_err(|e| format!("{}: {e}", p.display()))?;
        if !seen.insert(key) {
            return Ok(());
        }
        let m = read_module(p, roots)?;
        for r in m.requires.clone() {
            visit(&r.path, roots, seen, out)?;
        }
        out.push(m);
        Ok(())
    }
    let mut out = Vec::new();
    visit(entry, roots, &mut BTreeSet::new(), &mut out)?;
    Ok(out)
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

/// A form as the runtime value the reader gives for it (what `quote` emits).
pub(crate) fn quote_value(e: &SExpr) -> Result<String, String> {
    Emitter::quote(e)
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
/// The interpreter's track-verb does nothing for these (it tracks timers, sockets,
/// processes and channels, which no host file here offers: the message channels and the
/// timer's intervals stay interpreter-only, in rpc.wisp).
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
fn host_records(dir: &Path) -> Result<BTreeMap<String, (&'static str, Fields)>, String> {
    let mut out = BTreeMap::new();
    for file in HOST_FILES {
        let path = dir.join(file);
        if !path.exists() {
            continue;
        }
        for form in read_forms(&path)? {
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
type Fields = Vec<(String, SExpr)>;

/// The Granite fn giving a host record its type id: the one marshal registered for it by
/// name, or entered on first use (marshal then finds it the same way).
fn host_record_id_fn(name: &str) -> String {
    format!("wisp-host-rec--{}", mangle(name))
}

/// Whether the Wisp reader reads `s` as a number (the runtime's numeric-token?): a digit or
/// a dot after an optional sign, or inf, infinity or nan with an f32/f64 suffix. Granite's
/// tokenizer reads fewer: one like `inff64`, or an unsigned literal out of its type's
/// range, reaches the emitter as a symbol.
fn numeric_token(s: &str) -> bool {
    let rest = s.strip_prefix(['+', '-']).unwrap_or(s);
    match rest.chars().next() {
        Some(c) if c.is_ascii_digit() || c == '.' => true,
        Some(_) => ["f32", "f64"].iter().any(|suffix| {
            rest.strip_suffix(suffix).is_some_and(|base| {
                ["inf", "infinity", "nan"].contains(&base.to_ascii_lowercase().as_str())
            })
        }),
        None => false,
    }
}

/// A number literal as the runtime value the Wisp reader gives for it: a plain s32 directly,
/// anything else (a suffix, a float) through the runtime's own reader, read-number, so the
/// value (and any error) is the interpreter's.
fn number_literal(e: &SExpr) -> Option<String> {
    match e {
        SExpr::Int { value, ty, .. } => Some(match ty {
            Type::S32 if *value >= i32::MIN as i64 && *value <= i32::MAX as i64 => {
                format!("(integer {value})")
            }
            Type::S64 => format!("(read-number \"{value}s64\")"),
            Type::U64 => format!("(read-number \"{}u64\")", *value as u64),
            Type::U8 | Type::U16 | Type::U32 => format!(
                "(read-number \"{value}{}\")",
                scalar_type_name(ty).unwrap_or_default()
            ),
            _ => format!("(read-number \"{value}\")"),
        }),
        SExpr::Float { value, ty, .. } => {
            // `{:?}` gives "inf" and "NaN", which the reader reads only with a
            // suffix (`1.0e999` is inff64 interpreted): spell those its way
            let suffix = match (*ty == Type::F32, value.is_finite()) {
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
        SExpr::Sym(s, _) if numeric_token(s) => {
            Some(format!("(read-number {})", granite_string(s)))
        }
        _ => None,
    }
}

/// The type a number literal takes from a field declared `t`: the numeric ones but s32.
fn literal_type(t: &SExpr) -> Option<Type> {
    Some(match sym(t)? {
        "s64" => Type::S64,
        "u8" => Type::U8,
        "u16" => Type::U16,
        "u32" => Type::U32,
        "u64" => Type::U64,
        "f32" => Type::F32,
        "f64" => Type::F64,
        _ => return None,
    })
}

/// A constructor's argument: an integer literal with no suffix takes its field's type `want`,
/// as the interpreter's operand-hint has it.
fn typed_literal(arg: &SExpr, want: Option<Type>) -> SExpr {
    match (arg, want) {
        (
            SExpr::Int {
                value,
                ty: Type::S32,
                span,
            },
            Some(ty),
        ) => match ty {
            Type::F32 | Type::F64 => SExpr::Float {
                value: *value as f64,
                ty,
                span: span.clone(),
            },
            // read-number would print a negative one as its bits
            Type::U64 if *value < 0 => arg.clone(),
            ty => SExpr::Int {
                value: *value,
                ty,
                span: span.clone(),
            },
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
        literals: Vec<Option<Type>>,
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
    "quote", "if", "define", "lambda", "let", "begin", "and", "or", "cond", "match", "ok", "err",
    "list-new",
];

/// The types a record field or `(list-new T)` may name: the interpreter's known-type?,
/// with `records` the record names in scope.
/// The names a type is made of: `(list (option page))` -> page.
fn type_symbols(t: &SExpr, out: &mut Vec<String>) {
    match t {
        SExpr::Sym(s, _) => out.push(s.clone()),
        SExpr::List(v, _) => v.iter().skip(1).for_each(|x| type_symbols(x, out)),
        _ => {}
    }
}

fn check_type(t: &SExpr, records: &BTreeSet<String>) -> Result<(), String> {
    match t {
        SExpr::Sym(s, _) => {
            let base = [
                "s32", "s64", "f32", "f64", "u8", "u16", "u32", "u64", "bool", "string", "unit",
            ];
            if base.contains(&s.as_str()) || records.contains(s) {
                Ok(())
            } else {
                Err(format!("type {s} isn't in the compiled subset"))
            }
        }
        SExpr::List(v, _) => match (v.first().and_then(sym), v.len()) {
            (Some("list" | "option"), 2) => check_type(&v[1], records),
            (Some("result"), 3) => {
                check_type(&v[1], records)?;
                check_type(&v[2], records)
            }
            _ => Err(format!("type {t:?} isn't in the compiled subset")),
        },
        _ => Err(format!("type {t:?} isn't in the compiled subset")),
    }
}

struct Emitter {
    /// per module name: its top-level names
    globals: BTreeMap<String, BTreeMap<String, Global>>,
    /// per module name: the names visible from the modules it requires, as it imports them
    imports: BTreeMap<String, BTreeMap<String, Global>>,
    /// lifted lambdas and adapters: (id, Granite fn source)
    lifted: Vec<String>,
    /// per module name: the record names it can use as types (its own and its requires'
    /// provided), each with its type-id fn
    records: BTreeMap<String, BTreeMap<String, String>>,
    /// the builtin names the program uses as values, which `wisp-builtin` calls
    builtin_values: BTreeSet<String>,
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

    fn lookup_global(&self, name: &str) -> Option<Global> {
        self.globals
            .get(&self.module)
            .and_then(|g| g.get(name))
            .or_else(|| self.imports.get(&self.module).and_then(|g| g.get(name)))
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
        args: &[SExpr],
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

    fn body(&mut self, forms: &[SExpr], locals: &[Local]) -> Result<String, String> {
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

    fn quote(e: &SExpr) -> Result<String, String> {
        if let Some(n) = number_literal(e) {
            return Ok(n);
        }
        Ok(match e {
            SExpr::Sym(s, _) => match s.as_str() {
                "true" | "#t" => "(boolean 1)".into(),
                "false" | "#f" => "(boolean 0)".into(),
                _ => format!("(symbol {})", granite_string(s)),
            },
            SExpr::Int { value, .. } => format!("(integer {value})"),
            SExpr::Str(s, _) => format!("(text {})", granite_string(s)),
            SExpr::List(v, _) => {
                let parts: Result<Vec<_>, _> = v.iter().map(Self::quote).collect();
                format!("(sequence {})", Self::list_of(&parts?))
            }
            other => return Err(format!("quote: {other:?} isn't in the compiled subset")),
        })
    }

    fn expr(&mut self, e: &SExpr, locals: &[Local]) -> Result<String, String> {
        if let Some(n) = number_literal(e) {
            return Ok(n);
        }
        match e {
            SExpr::Str(s, _) => Ok(format!("(text {})", granite_string(s))),
            SExpr::Sym(s, _) => self.var(s, locals),
            SExpr::List(v, _) if v.is_empty() => Err("() can't be evaluated".into()),
            SExpr::List(v, _) => self.form(v, locals),
            other => Err(format!("{other:?} isn't in the compiled subset")),
        }
    }

    fn var(&mut self, s: &str, locals: &[Local]) -> Result<String, String> {
        if let Some(l) = locals.iter().rev().find(|l| l.name == s) {
            return Ok(l.expr.clone());
        }
        match s {
            "true" | "#t" => return Ok("(boolean 1)".into()),
            "false" | "#f" => return Ok("(boolean 0)".into()),
            _ => {}
        }
        let found = match self.lookup_global(s) {
            Some(g) => Some(g),
            None => self.host_record_global(s),
        };
        Ok(match found {
            Some(Global::Value { granite }) => format!("({granite})"),
            Some(Global::Fn { adapter, .. }) => {
                format!(
                    "(closure (list-new value) (integer {adapter}) (list-new binding) \"#compiled\")"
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
            None => {
                self.builtin_values.insert(s.to_string());
                format!("(builtin {})", granite_string(s))
            }
        })
    }

    fn form(&mut self, v: &[SExpr], locals: &[Local]) -> Result<String, String> {
        let head = sym(&v[0]);
        let shadowed = head.is_some_and(|h| locals.iter().any(|l| l.name == h));
        if let (Some(h), false) = (head, shadowed) {
            if SPECIAL.contains(&h) {
                return self.special(h, v, locals);
            }
            let found = match self.lookup_global(h) {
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
                        let args: Vec<SExpr> = v[1..]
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
            } else {
                // not a local, not a define: a builtin. One with its own runtime function
                // is called directly (the interpreter routes its name there too, so the
                // code and messages are the same); any other goes by name.
                if let Some((wrapper, file)) = host_builtin(h) {
                    self.host_files.insert(file);
                    return self.with_args(&v[1..], locals, move |_, names| {
                        format!("({wrapper} {})", Self::list_of(&names))
                    });
                }
                // An unsuffixed literal takes an unsigned cast's type, and must fit it, as
                // in the interpreter; any other argument keeps its low bits.
                if let ("u8" | "u16" | "u32" | "u64", [_, SExpr::Int { value, ty, .. }]) = (h, v)
                    && *ty == Type::S32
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

    fn special(&mut self, h: &str, v: &[SExpr], locals: &[Local]) -> Result<String, String> {
        match h {
            "quote" => match v {
                [_, q] => Self::quote(q),
                _ => Err("quote takes one form".into()),
            },
            "if" => {
                if v.len() != 4 {
                    return Ok("(failure \"if expects condition, then, else\")".into());
                }
                let c = self.fresh("cond");
                let ce = self.expr(&v[1], locals)?;
                let t = self.expr(&v[2], locals)?;
                let f = self.expr(&v[3], locals)?;
                Ok(format!(
                    "(let ({c} {ce}) (if (failed? {c}) {c} (if (truthy? {c}) {t} {f})))"
                ))
            }
            "begin" => self.body(&v[1..], locals),
            "let" => {
                let bindings = v
                    .get(1)
                    .and_then(let_bindings)
                    .ok_or("let expects (name value) or ((name value) ...)")?;
                // every value is compiled outside the let: no binding sees another
                let mut inner = locals.to_vec();
                let mut values = vec![];
                for pair in bindings {
                    let [name, value] = pair else {
                        return Err("let in the compiled subset takes (name value)".into());
                    };
                    let name = sym(name).ok_or("let binds a symbol")?;
                    if inner[locals.len()..].iter().any(|l| l.name == name) {
                        return Err(format!("let binds {name} twice"));
                    }
                    let n = self.fresh(name);
                    values.push((n.clone(), self.expr(value, locals)?));
                    inner.push(Local {
                        name: name.into(),
                        expr: n,
                    });
                }
                let body = self.body(&v[2..], &inner)?;
                Ok(values.into_iter().rev().fold(body, |body, (n, ve)| {
                    format!("(let ({n} {ve}) (if (failed? {n}) {n} {body}))")
                }))
            }
            "and" | "or" => {
                if v.len() == 1 {
                    return Ok(format!("(boolean {})", if h == "and" { 1 } else { 0 }));
                }
                self.and_or(h == "and", &v[1..], locals)
            }
            "cond" => self.cond(&v[1..], locals),
            "lambda" => self.lambda(v, locals),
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
                let records = self.records.get(&self.module).cloned().unwrap_or_default();
                check_type(&v[1], &records.keys().cloned().collect())?;
                let t = Self::quote(&v[1])?;
                let mut out = format!(
                    "(if (i32.eq (known-type? {t} \"\") 0) (failure \"unsupported element or payload type\") (typed-list {t} (list-new value)))"
                );
                // a record enters the runtime's types on first use (record_id_fn), and
                // known-type? looks there: so enter each record the type names first, or a
                // (list-new seen-entry) before any seen-entry is made fails (the interpreter
                // declares a module's records as it loads it)
                let mut names = Vec::new();
                type_symbols(&v[1], &mut names);
                for name in names.iter().rev() {
                    if let Some(id) = records.get(name) {
                        out =
                            format!("(if (i32.lt_s ({id}) 0) (failure \"no record type\") {out})");
                    }
                }
                Ok(out)
            }
            "match" => self.matching(v, locals),
            _ => unreachable!(),
        }
    }

    /// `(match e ((case binding ...) body) ...)` over a result, option, variant or record,
    /// as the interpreter's eval-match: the arms checked against the value's cases first,
    /// then the first arm naming its case.
    fn matching(&mut self, v: &[SExpr], locals: &[Local]) -> Result<String, String> {
        if v.len() < 3 {
            return Ok("(failure \"match expects a value and arms\")".into());
        }
        let mut arms = Vec::new();
        for arm in &v[2..] {
            let (pattern, body) = match items(arm) {
                Some([p, b]) => (p, b),
                _ => return Err("match arms are ((case binding ...) body)".into()),
            };
            let names = items(pattern)
                .filter(|p| !p.is_empty())
                .ok_or("match expects a case pattern")?
                .iter()
                .map(|p| sym(p).map(String::from).ok_or("match patterns are symbols"))
                .collect::<Result<Vec<_>, _>>()?;
            for (i, b) in names.iter().enumerate().skip(1) {
                if names[i + 1..].contains(b) {
                    return Err(format!("match: binding {b} twice in one pattern"));
                }
            }
            arms.push((names, body));
        }
        let m = self.fresh("match");
        let cases = self.fresh("cases");
        let problem = self.fresh("arms");
        let fields = self.fresh("fields");
        let case = self.fresh("case");
        let scrutinee = self.expr(&v[1], locals)?;
        let patterns: Vec<String> = arms
            .iter()
            .map(|(names, _)| {
                let syms: Vec<String> = names
                    .iter()
                    .map(|n| format!("(symbol {})", granite_string(n)))
                    .collect();
                format!("(sequence {})", Self::list_of(&syms))
            })
            .collect();
        let mut chosen = String::from("(failure \"no matching variant case\")");
        for (names, body) in arms.iter().rev() {
            let mut inner = locals.to_vec();
            for (i, b) in names[1..].iter().enumerate() {
                inner.push(Local {
                    name: b.clone(),
                    expr: format!("(list-get {fields} {i})"),
                });
            }
            let b = self.expr(body, &inner)?;
            chosen = format!(
                "(if (string=? {case} {}) {b} {chosen})",
                granite_string(&names[0])
            );
        }
        Ok(format!(
            "(let ({m} {scrutinee}) (if (failed? {m}) {m}\n  (let ({cases} (wisp-match-cases {m})) (if (failed? {cases}) {cases}\n    (let ({problem} (wisp-match-problem (items-of {cases}) {pats} 0)) (if (failed? {problem}) {problem}\n      (let ({case} (wisp-case-name {m})) (let ({fields} (wisp-case-fields {m}))\n        {chosen}))))))))",
            pats = Self::list_of(&patterns)
        ))
    }

    fn and_or(&mut self, conj: bool, ops: &[SExpr], locals: &[Local]) -> Result<String, String> {
        let [first, rest @ ..] = ops else {
            unreachable!()
        };
        if rest.is_empty() {
            return self.expr(first, locals);
        }
        let n = self.fresh("logic");
        let fe = self.expr(first, locals)?;
        let more = self.and_or(conj, rest, locals)?;
        let (on_true, on_false) = if conj {
            (more, n.clone())
        } else {
            (n.clone(), more)
        };
        Ok(format!(
            "(let ({n} {fe}) (if (failed? {n}) {n} (if (truthy? {n}) {on_true} {on_false})))"
        ))
    }

    fn cond(&mut self, clauses: &[SExpr], locals: &[Local]) -> Result<String, String> {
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
            self.body(&parts[1..], locals)?
        };
        let otherwise = self.cond(rest, locals)?;
        Ok(format!(
            "(let ({n} {te}) (if (failed? {n}) {n} (if (truthy? {n}) {then} {otherwise})))"
        ))
    }

    /// The names a form refers to that `bound` doesn't cover (its free variables), in
    /// first-use order, for what a lambda captures.
    fn free(e: &SExpr, bound: &mut Vec<String>, out: &mut Vec<String>) {
        match e {
            SExpr::Sym(s, _) => {
                if !bound.contains(s) && !out.contains(s) {
                    out.push(s.clone());
                }
            }
            SExpr::List(v, _) => match v.first().and_then(sym) {
                Some("quote") => {}
                Some("lambda") => {
                    let params: Vec<String> = v
                        .get(1)
                        .and_then(items)
                        .map(|p| p.iter().filter_map(sym).map(String::from).collect())
                        .unwrap_or_default();
                    let mark = bound.len();
                    bound.extend(params);
                    for f in &v[2..] {
                        Self::free(f, bound, out);
                    }
                    bound.truncate(mark);
                }
                Some("match") => {
                    if let Some(e) = v.get(1) {
                        Self::free(e, bound, out);
                    }
                    for arm in v.iter().skip(2) {
                        if let Some([pattern, body]) = items(arm) {
                            let mark = bound.len();
                            for b in items(pattern).unwrap_or(&[]).iter().skip(1) {
                                if let Some(n) = sym(b) {
                                    bound.push(n.into());
                                }
                            }
                            Self::free(body, bound, out);
                            bound.truncate(mark);
                        }
                    }
                }
                Some("let") => {
                    if let Some(bindings) = v.get(1).and_then(let_bindings) {
                        for value in bindings.iter().filter_map(|b| b.get(1)) {
                            Self::free(value, bound, out);
                        }
                        let mark = bound.len();
                        bound.extend(
                            bindings
                                .iter()
                                .filter_map(|b| b.first().and_then(sym))
                                .map(String::from),
                        );
                        for f in &v[2..] {
                            Self::free(f, bound, out);
                        }
                        bound.truncate(mark);
                    }
                }
                _ => {
                    for f in v {
                        Self::free(f, bound, out);
                    }
                }
            },
            _ => {}
        }
    }

    /// A lambda as a value: lift its body into `(fn wisp-lambda-ID ((cap) (args)) value)`,
    /// capturing the locals it uses.
    fn lambda(&mut self, v: &[SExpr], locals: &[Local]) -> Result<String, String> {
        let params: Vec<String> = v
            .get(1)
            .and_then(items)
            .ok_or("lambda expects a parameter list")?
            .iter()
            .map(|p| {
                sym(p)
                    .map(String::from)
                    .ok_or("lambda parameters are symbols")
            })
            .collect::<Result<_, _>>()?;
        let mut free = Vec::new();
        let mut bound = params.clone();
        for f in &v[2..] {
            Self::free(f, &mut bound, &mut free);
        }
        let captured: Vec<Local> = free
            .iter()
            .filter_map(|n| locals.iter().rev().find(|l| &l.name == n).cloned())
            .collect();
        let id = self.lift(&params, &captured, &v[2..])?;
        let caps: Vec<String> = captured.iter().map(|l| l.expr.clone()).collect();
        Ok(format!(
            "(closure {} (integer {id}) (list-new binding) \"#compiled\")",
            Self::list_of(&caps)
        ))
    }

    /// Lift a function body: its captures are `cap`'s items in order, its parameters
    /// `args`'s. Returns its dispatch id.
    fn lift(
        &mut self,
        params: &[String],
        captured: &[Local],
        body: &[SExpr],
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
            "(fn wisp-lambda-{id} ((cap (list value)) (args (list value))) value\n  (if (i32.ne (list-len args) {n}) (failure \"wrong number of arguments\")\n    (if (wisp-out-of-steps) (failure \"evaluation step limit\")\n      {b})))"
        ));
        Ok(id)
    }
}

/// What compiled `match` calls: the interpreter's eval-match checks (matching.wisp, which
/// is the evaluator's, so not in the runtime), over the value's cases.
const MATCH_SUPPORT: &str = r#"; match (the evaluator's matching.wisp, for compiled code)
(fn wisp-record-field-types ((schema (list value)) (index s32) (acc (list value))) (list value)
  (if (i32.ge_s index (list-len schema)) acc
    (wisp-record-field-types schema (i32.add index 1) (list-push acc (field-type (list-get schema index))))))
(fn wisp-match-cases ((v value)) value
  (value-case v
    ((compound ty case-name fields)
      (let (cases (compound-cases ty))
        (if (i32.eq (list-len cases) 0) (failure "match expects an option, result, or variant") (sequence cases))))
    ((aggregate name id case-name fields)
      (let (ty (list-get (global.get $types) id))
        (sequence (if (named-type.variant? ty) (named-type.schema ty)
          (list-push (list-new value)
            (sequence (wisp-record-field-types (named-type.schema ty) 0 (list-push (list-new value) (symbol name)))))))))
    (else (failure "match expects an option, result, variant, or record"))))
(fn wisp-find-case ((cases (list value)) (name string) (index s32)) (list value)
  (if (i32.ge_s index (list-len cases)) (list-new value)
    (let (parts (items-of (list-get cases index)))
      (if (string=? name (symbol-name (list-get parts 0))) parts
        (wisp-find-case cases name (i32.add index 1))))))
(fn wisp-match-problem ((cases (list value)) (patterns (list value)) (index s32)) value
  (if (i32.ge_s index (list-len patterns)) (nil)
    (let (pattern (items-of (list-get patterns index)))
      (let (case (wisp-find-case cases (symbol-name (list-get pattern 0)) 0))
        (if (i32.eq (list-len case) 0) (failure "unknown variant case in match")
          (if (i32.ne (list-len case) (list-len pattern)) (failure "wrong number of pattern bindings")
            (wisp-match-problem cases patterns (i32.add index 1))))))))
(fn wisp-case-name ((v value)) string
  (value-case v ((compound ty case-name fields) case-name) ((aggregate name id case-name fields) case-name) (else "")))
(fn wisp-case-fields ((v value)) (list value)
  (value-case v ((compound ty case-name fields) fields) ((aggregate name id case-name fields) fields) (else (list-new value))))

"#;

/// The emitted Granite program for `entry` and the modules it requires: the runtime, a
/// step budget, every module's functions, and the closure dispatcher. Exports are added by
/// the caller (contract-out's, or a test's).
pub(crate) fn emit_wisp(entry: &Path, roots: &[PathBuf], runtime: &Path) -> Result<String, String> {
    emit_wisp_shared(entry, roots, runtime, &[])
}

/// [`emit_wisp`], with the modules in `shared` (modules the entry requires, which the bundle
/// also loads interpreted) given exports of their own: their contracted provides, so
/// interpreted code calls this package's one copy of them and their state (one copy per
/// module; lux, ivo). Each must provide only contracted functions and its records: a value
/// would cross the contract as a copy, and its state would be doubled again.
pub(crate) fn emit_wisp_shared(
    entry: &Path,
    roots: &[PathBuf],
    runtime: &Path,
    shared: &[String],
) -> Result<String, String> {
    let modules = load_modules(entry, roots)?;
    let mut em = Emitter {
        globals: BTreeMap::new(),
        imports: BTreeMap::new(),
        lifted: vec![],
        records: BTreeMap::new(),
        builtin_values: BTreeSet::new(),
        host_files: BTreeSet::new(),
        host_records: host_records(runtime.parent().unwrap_or(Path::new(".")))?,
        used_host_records: BTreeSet::new(),
        next_id: 0,
        next_var: 0,
        module: String::new(),
    };
    // every module's top-level names first, so order of defines doesn't matter
    let mut by_path: Vec<(String, Vec<String>, BTreeMap<String, Global>)> = vec![];
    for m in &modules {
        let mut g = BTreeMap::new();
        for (name, value) in &m.defines {
            let granite = format!("w--{}--{}", mangle(&m.name), mangle(name));
            let lambda = items(value).filter(|v| v.first().and_then(sym) == Some("lambda"));
            match lambda.and_then(|v| v.get(1)).and_then(items) {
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
            let types: Result<Vec<String>, String> =
                fields.iter().map(|(_, t)| Emitter::quote(t)).collect();
            g.insert(
                rname.clone(),
                Global::Ctor {
                    name: rname.clone(),
                    id: id.clone(),
                    types: Emitter::list_of(&types?),
                    literals: fields.iter().map(|(_, t)| literal_type(t)).collect(),
                },
            );
            for (index, (fname, _)) in fields.iter().enumerate() {
                g.insert(
                    format!("{rname}.{fname}"),
                    Global::Field {
                        name: rname.clone(),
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
    // A record's name as a type is session-wide in the interpreter, not an import, so every
    // record a required module provides is in scope by its own name, whatever the import set.
    let mut type_scope: BTreeMap<String, BTreeMap<String, String>> = BTreeMap::new();
    // what each module provides: a name of its own or one it requires, and with a record's
    // constructor its accessors (the interpreter's provide-accessors)
    let mut provided: BTreeMap<String, BTreeMap<String, Global>> = BTreeMap::new();
    for m in &modules {
        let mut seen: BTreeMap<String, Global> = BTreeMap::new();
        let mut from: BTreeMap<String, (String, String)> = BTreeMap::new();
        let types = type_scope.entry(m.name.clone()).or_default();
        for r in &m.requires {
            let dep = read_module(&r.path, roots)?;
            let provides = provided
                .get(&dep.name)
                .ok_or_else(|| format!("module dependency cycle: {}", dep.name))?;
            let names = r
                .set
                .names(&dep.name, &provides.keys().cloned().collect::<Vec<_>>())
                .map_err(|e| format!("{}: {e}", m.name))?;
            for (local, p) in names {
                let provide = (dep.name.clone(), p.clone());
                if let Some(prior) = from.insert(local.clone(), provide.clone())
                    && prior != provide
                {
                    return Err(format!(
                        "{}: conflicting import: {local} from {} and {}",
                        m.name, prior.0, dep.name
                    ));
                }
                seen.insert(local, provides[&p].clone());
            }
            for x in provides.values() {
                if let Global::Ctor { name, id, .. } = x {
                    types.insert(name.clone(), id.clone());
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
            if let Global::Ctor { id: record, .. } = x {
                let fields = seen.iter().chain(own).filter(|(n, x)| {
                    n.strip_prefix(p.as_str())
                        .is_some_and(|f| f.starts_with('.'))
                        && matches!(x, Global::Field { id, .. } if id == record)
                });
                out.extend(fields.map(|(n, x)| (n.clone(), x.clone())));
            }
        }
        provided.insert(m.name.clone(), out);
        em.imports.insert(m.name.clone(), seen);
    }
    for m in &modules {
        let own = m
            .records
            .iter()
            .map(|(n, _)| (n.clone(), record_id_fn(&m.name, n)));
        let types = type_scope.entry(m.name.clone()).or_default();
        types.extend(own);
        let scope: BTreeSet<String> = types.keys().cloned().collect();
        for (rname, fields) in &m.records {
            for (fname, t) in fields {
                check_type(t, &scope)
                    .map_err(|e| format!("{}: record {rname}, field {fname}: {e}", m.name))?;
            }
        }
        em.records.insert(m.name.clone(), types.clone());
    }
    // an adapter per top-level function, so it can be passed as a value
    let mut adapters = vec![];
    for m in &modules {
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
    for m in &modules {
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
        ";; Generated by granite's wisp_emit from {} (compiled Wisp, M2): do not edit.\n(include {})\n\n",
        entry.display(),
        granite_string(&runtime.display().to_string())
    );
    out.push_str(
        "; the runtime's tables, set up once by every export before it runs (the interpreter's\n; ensure-started)\n(global $wisp-started s32 mut 0)\n(fn wisp-start () s32\n  (if (global.get $wisp-started) 0\n    (begin\n      (global.set $types (list-new named-type))\n      (global.set $instances (list-new trait-implementation))\n      (global.set $wisp-started 1)\n      0)))\n\n; the step budget: an export sets it, every compiled function entry spends one, and\n; what the builtins copied since the last (runtime-support.wisp's take-copy-steps)\n(global $wisp-steps s32 mut 0)\n(fn wisp-out-of-steps () s32\n  (begin\n    (global.set $wisp-steps (i32.sub (global.get $wisp-steps) (take-copy-steps)))\n    (if (i32.le_s (global.get $wisp-steps) 0) 1\n      (begin (global.set $wisp-steps (i32.sub (global.get $wisp-steps) 1)) 0))))\n\n",
    );
    out.push_str(MATCH_SUPPORT);
    // every value define, in module and source order (each module's start, wisp-init--<m>)
    let mut value_defines: Vec<(String, String)> = Vec::new();
    for m in &modules {
        for (rname, fields) in &m.records {
            let id = record_id_fn(&m.name, rname);
            let mut schema = Vec::new();
            for (fname, t) in fields {
                schema.push(format!(
                    "(sequence (list-push (list-push (list-new value) (symbol {})) {}))",
                    granite_string(fname),
                    Emitter::quote(t)?
                ));
            }
            out.push_str(&format!(
                "; record {rname}: its id in $types, entered on first use\n(global ${id} s32 mut -1)\n(fn {id} () s32\n  (if (i32.ge_s (global.get ${id}) 0) (global.get ${id})\n    (let (id (list-len (global.get $types)))\n      (begin\n        (global.set $types (list-push (global.get $types) (named-type {n} id 0 {schema})))\n        (global.set ${id} id)\n        id))))\n\n",
                n = granite_string(rname),
                schema = Emitter::list_of(&schema)
            ));
        }
    }
    for m in &modules {
        em.module = m.name.clone();
        for (name, value) in &m.defines {
            let g = em.globals[&m.name][name].clone();
            match g {
                Global::Fn { granite, .. } => {
                    let v = items(value).unwrap();
                    let params: Vec<String> = items(&v[1])
                        .unwrap()
                        .iter()
                        .map(|p| {
                            sym(p)
                                .map(String::from)
                                .ok_or("lambda parameters are symbols")
                        })
                        .collect::<Result<_, _>>()?;
                    let locals: Vec<Local> = params
                        .iter()
                        .map(|p| Local {
                            name: p.clone(),
                            expr: format!("p-{}", mangle(p)),
                        })
                        .collect();
                    let body = em
                        .body(&v[2..], &locals)
                        .map_err(|e| format!("{}.{}: {e}", m.name, name))?;
                    let ps: Vec<String> = params
                        .iter()
                        .map(|p| format!("(p-{} value)", mangle(p)))
                        .collect();
                    out.push_str(&format!(
                        "(fn {granite} ({}) value\n  (if (wisp-out-of-steps) (failure \"evaluation step limit\")\n    {body}))\n\n",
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
    let canon = |p: &Path| std::fs::canonicalize(p).unwrap_or_else(|_| p.to_path_buf());
    for m in &modules {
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
            if let Some(d) = modules.iter().find(|d| canon(&d.path) == canon(&r.path)) {
                let id = super::wisp_contract::module_ident(&d.name);
                init = format!(
                    "(let (r-{id} (wisp-init--{id}))\n        (if (failed? r-{id}) r-{id}\n          {init}))"
                );
            }
        }
        let id = super::wisp_contract::module_ident(&m.name);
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
                format!("({wrapper} args)")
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
        "(fn wisp-call ((f value) (args (list value))) value\n  (value-case f\n    ((closure cap body ignored-env home)\n      (value-case body\n        ((integer id) (wisp-dispatch id cap args))\n        (else (failure \"value is not callable\"))))\n    ((builtin name) (wisp-builtin name args))\n    ((constructor name id case-name types) (apply-constructor name id case-name types args))\n    ((field-reader name id index) (apply-field name id index args))\n    (else (failure \"value is not callable\"))))\n",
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
            super::wisp_contract::steps_export(&entry_module.name)
        } else {
            super::wisp_contract::steps_export_shared(&entry_module.name)
        });
        out.push_str(&super::wisp_contract::start_export(&entry_module.name));
        let visible = visible_records(entry_module, roots)?;
        for line in super::wisp_contract::records_decl(
            &entry_module.name,
            &visible,
            &entry_module.contracts,
        )?
        .lines()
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
            out.push_str(&super::wisp_contract::contract_export(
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
            "\n; host record {rname} ({file}): the id marshal registered for it by name, or entered here\n(global ${id} s32 mut -1)\n(fn {id} () s32\n  (if (i32.ge_s (global.get ${id}) 0) (global.get ${id})\n    (let (found (type-index {n}))\n      (let (id (if (i32.ge_s found 0) found (list-len (global.get $types))))\n        (begin\n          (if (i32.lt_s found 0)\n            (begin (global.set $types (list-push (global.get $types) (named-type {n} id 0 {schema}))) 0)\n            0)\n          (global.set ${id} id)\n          id)))))\n",
            n = granite_string(&rname),
            schema = Emitter::list_of(&schema)
        ));
    }
    // host calls: the interpreter's own wrappers and marshal, and the files holding exactly
    // the interfaces the program calls (host_builtin), beside the runtime
    if !em.host_files.is_empty() {
        let dir = runtime.parent().unwrap_or(Path::new("."));
        let mut host = String::from(
            "; host calls (wisp_emit's host_builtin): marshal, and the interfaces this package calls\n",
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
