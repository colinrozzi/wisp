//! Compiled Wisp's boundary (docs/changes/WISP-COMPILER.md, M2): a contracted provide as a
//! typed Granite export. Its Pack signature is the contract's, so a caller in any language
//! sees an ordinary interface, and Granite's validating decoder (#184) refuses wrong-typed
//! input before any of this runs.
//!
//! The export `wisp:module/<module>.wisp-pkg--<module>--<name>` (the actor imports it under
//! that same unique name, so no Granite import wrapper can collide) takes the caller's step
//! budget first, then the
//! contract's arguments, and answers `(result R string)`: the result in the contract's type,
//! or the error the interpreter would have given ("evaluation step limit", a failure value,
//! or a broken contract naming who broke it). The steps it used are then
//! `wisp:module/<module>.wisp-pkg-steps--<module>` (calls in an actor are one at a time), so the caller
//! adds exactly them to its own count.
//! Every value is converted by its declared type, never by inspecting it, and a result
//! that doesn't fit its contract is refused, blaming the module, as interpreted
//! contract-out does.
//!
//! The contract language here is the part with a Pack type: s32 s64 u16 u32 u64 bool string, (list c),
//! (option c), (result c e), and the module's own records, which cross as a Granite record
//! `wr--<module>--<name>` declared the same on both sides (records_decl), so the interface
//! hashes agree. A record value is the runtime's aggregate on either side, with that side's
//! id for the type: the package's own (its `$types`), or the interpreter's, which declared
//! the record when it registered the compiled module. bytes and tuples come next; `or`,
//! lambdas, maps and symbols never compile (an `or` has no Pack type outside a variant).

use crate::emit;
use crate::read::Form;

/// The records a module's contracts may name: each its owner (the module that declares
/// it: the entry module's own, or a required module's provided one), its name and its
/// fields, in order.
pub(crate) type Records = [(String, String, Vec<(String, Form)>)];

/// Which side of the boundary the code is for: it decides a record's type id.
#[derive(Clone, Copy, PartialEq)]
enum Side {
    /// the package: its own `$types`, entered on first use (emit.rs)
    Package,
    /// the actor's interpreter, which declared the record when it required the module
    Actor,
}

/// The helper fns a conversion writes; each is named by its prefix and a number, and
/// tagged by its export or caller so two never collide.
const HELPERS: [&str; 6] = [
    "wisp-map-",
    "wisp-check-",
    "wisp-walk-",
    "wisp-rin-",
    "wisp-oin-",
    "wisp-res-",
];

struct Boundary<'a> {
    module: &'a str,
    records: &'a Records,
    side: Side,
    fresh: usize,
    helpers: Vec<String>,
}

impl<'a> Boundary<'a> {
    fn new(module: &'a str, records: &'a Records, side: Side) -> Self {
        Boundary {
            module,
            records,
            side,
            fresh: 0,
            helpers: vec![],
        }
    }

    fn owner<'b>(&'b self, ty: &'b Form) -> &'b str {
        match ty {
            Form::Home { module, .. } => module,
            _ => self.module,
        }
    }

    fn record(&self, ty: &Form) -> Option<&'a Vec<(String, Form)>> {
        self.records
            .iter()
            .find(|(owner, n, _)| owner == self.owner(ty) && n == sym_of(ty))
            .map(|(_, _, fields)| fields)
    }

    fn next(&mut self) -> usize {
        self.fresh += 1;
        self.fresh
    }

    /// The Granite type for a contract, or why it has none (yet).
    fn contract_type(&self, c: &Form) -> Result<String, String> {
        match c {
            Form::Sym(s) | Form::Home { name: s, .. } => match s.as_str() {
                "s32" | "s64" | "u16" | "u32" | "u64" | "bool" => Ok(s.clone()),
                // a Wisp string is bytes, not UTF-8 text (bytes->string of a blob, a "\xff"
                // literal), and a CGRF string must be UTF-8 (pack-abi refuses one that isn't),
                // so it crosses as a packed list<u8>: any bytes, as the interpreter keeps them
                "string" => Ok("(list u8)".into()),
                "bytes" => Err("bytes contracts aren't in the compiled boundary yet".into()),
                other if self.record(c).is_some() => Ok(granite_record(self.owner(c), other)),
                other => Err(format!(
                    "contract {other} has no Pack type in the compiled boundary"
                )),
            },
            Form::List(v) => match (sym_of(&v[0]), v.len()) {
                ("list" | "option", 2) => Ok(format!(
                    "({} {})",
                    sym_of(&v[0]),
                    self.contract_type(&v[1])?
                )),
                ("result", 3) => Ok(format!(
                    "(result {} {})",
                    self.contract_type(&v[1])?,
                    self.contract_type(&v[2])?
                )),
                ("or", _) => Err(
                    "an (or ...) contract has no Pack type outside a variant: interpreted only"
                        .into(),
                ),
                ("tuple", _) => {
                    Err("(tuple ...) contracts aren't in the compiled boundary yet".into())
                }
                _ => Err(format!("contract {c:?} isn't in the compiled boundary")),
            },
            _ => Err(format!("contract {c:?} isn't in the compiled boundary")),
        }
    }

    /// The runtime's type value for a contract (what `(list-new T)` or a record's schema
    /// holds), for the typed lists and compounds a conversion builds.
    fn type_value(&self, c: &Form) -> String {
        match c {
            Form::Home { .. } => format!("(nominal-at {})", self.record_id(c)),
            Form::Sym(s) => format!("(symbol \"{s}\")"),
            Form::List(v) if v.len() == 3 => format!(
                "(result-type {} {})",
                self.type_value(&v[1]),
                self.type_value(&v[2])
            ),
            Form::List(v) => format!(
                "(unary-type \"{}\" {})",
                sym_of(&v[0]),
                self.type_value(&v[1])
            ),
            _ => "(nil)".into(),
        }
    }

    /// A record's type id on this side.
    fn record_id(&self, c: &Form) -> String {
        let name = sym_of(c);
        match self.side {
            Side::Package => format!("({})", emit::record_id_fn(self.owner(c), name)),
            Side::Actor => format!(
                "(owned-type-index \"{name}\" \"{}\" (i32.sub (list-len (global.get $types)) 1))",
                self.owner(c)
            ),
        }
    }

    /// Granite code turning `expr` (of the contract's Granite type) into a Wisp value.
    fn wisp_value(&mut self, c: &Form, expr: &str) -> Result<String, String> {
        let t = self.contract_type(c)?;
        Ok(match c {
            Form::Sym(s) | Form::Home { name: s, .. } => match s.as_str() {
                "s32" => format!("(integer {expr})"),
                "s64" => format!("(wide-integer {expr})"),
                "u16" | "u32" => format!("({s}-value (s32 {expr}))"),
                "u64" => format!("(u64-value (s64 {expr}))"),
                "bool" => format!("(boolean (s32 {expr}))"),
                "string" => format!("(text (string-from-bytes {expr}))"),
                name => {
                    // a record: the runtime's aggregate, each field converted by its type
                    let fields = self.record(c).ok_or("no such record")?;
                    let n = self.next();
                    let mut items = String::from("(list-new value)");
                    for (f, ft) in fields {
                        let get = format!("({t}.{} r)", module_ident(f));
                        items = format!("(list-push {items} {})", self.wisp_value(ft, &get)?);
                    }
                    self.helpers.push(format!(
                        "(fn wisp-rin-{n} ((r {t})) value\n  (aggregate \"{name}\" {id} \"{name}\" {items}))",
                        id = self.record_id(c)
                    ));
                    format!("(wisp-rin-{n} {expr})")
                }
            },
            Form::List(v) => {
                let n = self.next();
                match sym_of(&v[0]) {
                    "list" => {
                        // each element converted, as a typed list of the element's type (as
                        // the host's lists decode)
                        let et = self.contract_type(&v[1])?;
                        let elem = self.wisp_value(&v[1], "(list-get xs i)")?;
                        self.helpers.push(format!(
                            "(fn wisp-map-{n} ((xs (list {et})) (i s32) (out (list value))) (list value)\n  (if (i32.ge_s i (list-len xs)) out\n    (wisp-map-{n} xs (i32.add i 1) (list-push out {elem}))))"
                        ));
                        format!(
                            "(typed-list {} (wisp-map-{n} {expr} 0 (list-new value)))",
                            self.type_value(&v[1])
                        )
                    }
                    "option" => {
                        let some = self.wisp_value(&v[1], "y")?;
                        let ty = self.type_value(c);
                        self.helpers.push(format!(
                            "(fn wisp-oin-{n} ((x {t})) value\n  (match x\n    ((some y) (compound {ty} \"some\" (list-push (list-new value) {some})))\n    ((none) (compound {ty} \"none\" (list-new value)))))"
                        ));
                        format!("(wisp-oin-{n} {expr})")
                    }
                    _ => {
                        // (result c e)
                        let ok = self.wisp_value(&v[1], "y")?;
                        let er = self.wisp_value(&v[2], "y")?;
                        let ty = self.type_value(c);
                        self.helpers.push(format!(
                            "(fn wisp-res-{n} ((x {t})) value\n  (match x\n    ((ok y) (compound {ty} \"ok\" (list-push (list-new value) {ok})))\n    ((err y) (compound {ty} \"err\" (list-push (list-new value) {er})))))"
                        ));
                        format!("(wisp-res-{n} {expr})")
                    }
                }
            }
            _ => return Err(format!("contract {c:?}")),
        })
    }

    /// A Granite function checking a Wisp value `v` against the contract and turning it
    /// into the contract's Granite type, answering `(result T string)`; its name.
    fn wisp_check(&mut self, c: &Form) -> Result<String, String> {
        let n = self.next();
        let t = self.contract_type(c)?;
        let name = format!("wisp-check-{n}");
        let refuse = format!("(err {t} string \"{}\")", contract_text(c));
        let body = match c {
            Form::Sym(s) | Form::Home { name: s, .. } => match s.as_str() {
                "s32" => format!("(value-case v ((integer x) (ok s32 string x)) (else {refuse}))"),
                "s64" => format!(
                    "(value-case v ((wide-integer x) (ok s64 string x)) ((integer x) (ok s64 string (i64.extend_i32_s x))) (else {refuse}))"
                ),
                "u16" | "u32" | "u64" => format!(
                    "(value-case v (({s}-value x) (ok {s} string ({s} x))) (else {refuse}))"
                ),
                "bool" => format!(
                    "(value-case v ((boolean x) (ok bool string (bool (i32.ne x 0)))) (else {refuse}))"
                ),
                "string" => {
                    format!(
                        "(value-case v ((text x) (ok {t} string (string-to-bytes x))) (else {refuse}))"
                    )
                }
                _ => {
                    // a record: this side's type, then each field checked in order
                    let fields = self.record(c).ok_or("no such record")?;
                    let checks = fields
                        .iter()
                        .map(|(_, ft)| self.wisp_check(ft))
                        .collect::<Result<Vec<_>, _>>()?;
                    let names: Vec<String> = (0..fields.len()).map(|i| format!("f{i}")).collect();
                    let mut built = format!("(ok {t} string ({t} {}))", names.join(" "));
                    for (i, check) in checks.iter().enumerate().rev() {
                        built = format!(
                            "(match ({check} (list-get fields {i}))\n        ((ok f{i}) {built})\n        ((err why) (err {t} string why)))"
                        );
                    }
                    format!(
                        "(value-case v\n    ((aggregate name id case-name fields)\n      (if (i32.and (i32.eq id {id}) (i32.eq (list-len fields) {count}))\n        {built}\n        {refuse}))\n    (else {refuse}))",
                        id = self.record_id(c),
                        count = fields.len()
                    )
                }
            },
            Form::List(v) => match sym_of(&v[0]) {
                "list" => {
                    let elem = self.wisp_check(&v[1])?;
                    let et = self.contract_type(&v[1])?;
                    let walk = format!("wisp-walk-{n}");
                    self.helpers.push(format!(
                        "(fn {walk} ((items (list value)) (i s32) (out (list {et}))) (result (list {et}) string)\n  (if (i32.ge_s i (list-len items)) (ok (list {et}) string out)\n    (match ({elem} (list-get items i))\n      ((ok x) ({walk} items (i32.add i 1) (list-push out x)))\n      ((err why) (err (list {et}) string why)))))"
                    ));
                    format!(
                        "(value-case v ((sequence items) ({walk} items 0 (list-new {et}))) ((typed-list ty items) ({walk} items 0 (list-new {et}))) (else {refuse}))"
                    )
                }
                "option" => {
                    let inner = self.wisp_check(&v[1])?;
                    let it = self.contract_type(&v[1])?;
                    format!(
                        "(value-case v\n    ((compound ty case-name fields)\n      (if (i32.and (string=? case-name \"some\") (i32.eq (list-len fields) 1))\n        (match ({inner} (list-get fields 0))\n          ((ok x) (ok {t} string (some {it} x)))\n          ((err why) (err {t} string why)))\n        (if (i32.and (string=? case-name \"none\") (i32.eq (list-len fields) 0))\n          (ok {t} string (none {it}))\n          {refuse})))\n    (else {refuse}))"
                    )
                }
                _ => {
                    // (result c e)
                    let okc = self.wisp_check(&v[1])?;
                    let erc = self.wisp_check(&v[2])?;
                    let (ot, et) = (self.contract_type(&v[1])?, self.contract_type(&v[2])?);
                    format!(
                        "(value-case v\n    ((compound ty case-name fields)\n      (if (i32.ne (list-len fields) 1) {refuse}\n        (if (string=? case-name \"ok\")\n          (match ({okc} (list-get fields 0))\n            ((ok x) (ok {t} string (ok {ot} {et} x)))\n            ((err why) (err {t} string why)))\n          (if (string=? case-name \"err\")\n            (match ({erc} (list-get fields 0))\n              ((ok x) (ok {t} string (err {ot} {et} x)))\n              ((err why) (err {t} string why)))\n            {refuse}))))\n    (else {refuse}))"
                    )
                }
            },
            _ => return Err(format!("contract {c:?}")),
        };
        self.helpers.push(format!(
            "(fn {name} ((v value)) (result {t} string)\n  {body})"
        ));
        Ok(name)
    }
}

fn sym_of(e: &Form) -> &str {
    match e {
        Form::Sym(s) | Form::Home { name: s, .. } => s,
        _ => "",
    }
}

fn contract_text(c: &Form) -> String {
    match c {
        Form::Sym(s) | Form::Home { name: s, .. } => s.clone(),
        Form::List(v) => format!(
            "({})",
            v.iter().map(contract_text).collect::<Vec<_>>().join(" ")
        ),
        _ => "?".into(),
    }
}

/// A module's record as a Granite record name.
fn granite_record(module: &str, name: &str) -> String {
    format!("wr--{}--{}", module_ident(module), module_ident(name))
}

/// The helper names in `text` (an export or caller and its helpers), tagged.
fn tag_helpers(text: &str, tag: &str) -> String {
    let mut text = text.to_string();
    for prefix in HELPERS {
        text = text.replace(prefix, &format!("{prefix}{tag}-"));
    }
    text
}

/// The (-> arg ... result) parts of a provide's contract: the result and the arguments.
fn arrow<'c>(
    module: &str,
    name: &str,
    contract: &'c Form,
) -> Result<(&'c Form, &'c [Form]), String> {
    let parts = match contract {
        Form::List(v) if sym_of(&v[0]) == "->" => &v[1..],
        _ => {
            return Err(format!(
                "{module}/{name}: a provide's contract is (-> arg ... result)"
            ));
        }
    };
    parts
        .split_last()
        .ok_or_else(|| "(->) needs a result".into())
}

/// The records a contract names, and the records their fields name, in first-use order.
fn used_records(c: &Form, records: &Records, out: &mut Vec<usize>) {
    match c {
        Form::Home { name, module } => {
            if let Some(i) = records
                .iter()
                .position(|(owner, n, _)| owner == module && n == name)
                && !out.contains(&i)
            {
                out.push(i);
                for (_, ft) in &records[i].2 {
                    used_records(ft, records, out);
                }
            }
        }
        Form::List(v) => {
            for x in v.iter().skip(1) {
                used_records(x, records, out);
            }
        }
        _ => {}
    }
}

/// The Granite records a module's contracts carry, declared the same in the package and
/// in the actor (so their Pack types, and the interface hashes, agree).
pub(crate) fn records_decl(
    module: &str,
    records: &Records,
    contracts: &[(String, Form)],
) -> Result<String, String> {
    let mut used = Vec::new();
    for (_, c) in contracts {
        used_records(c, records, &mut used);
    }
    let b = Boundary::new(module, records, Side::Package);
    let mut out = String::new();
    // a record's field types are declared before it
    for &index in used.iter().rev() {
        let (owner, r, fields) = &records[index];
        let mut decl = format!("(record {}", granite_record(owner, r));
        for (f, ft) in fields {
            let t = b
                .contract_type(ft)
                .map_err(|e| format!("{module}: record {r}, field {f}: {e}"))?;
            decl.push_str(&format!(" ({} {t})", module_ident(f)));
        }
        decl.push_str(")\n");
        out.push_str(&decl);
    }
    Ok(out)
}

/// The export for one contracted provide: `(export "wisp:module/<module>.<name>" (fn ...))`
/// and its helpers. `target_fn` is the compiled function (taking Wisp values).
pub(crate) fn contract_export(
    module: &str,
    records: &Records,
    name: &str,
    contract: &Form,
    target_fn: &str,
) -> Result<String, String> {
    let (result, args) = arrow(module, name, contract)?;
    let mut b = Boundary::new(module, records, Side::Package);
    let mut params = vec!["(wisp-budget s32)".to_string()];
    let mut values = Vec::new();
    for (i, a) in args.iter().enumerate() {
        let t = b
            .contract_type(a)
            .map_err(|e| format!("{module}/{name}: argument {}: {e}", i + 1))?;
        params.push(format!("(a{i} {t})"));
        values.push(b.wisp_value(a, &format!("a{i}"))?);
    }
    let rt = b
        .contract_type(result)
        .map_err(|e| format!("{module}/{name}: result: {e}"))?;
    let check = b.wisp_check(result)?;
    let blame = format!(
        "{module}/{name} returned a value its contract {} doesn't admit",
        contract_text(result)
    );
    let export = format!(
        "(export \"wisp:module/{module}.wisp-pkg--{m}--{n}\" (fn wisp-export-{m}--{n} ({params}) (result {rt} (list u8))\n  (begin\n    (wisp-start)\n    (global.set $wisp-steps wisp-budget)\n    (start-heap)\n    (let (r (limited (let (init (wisp-init--{m})) (if (failed? init) init ({target_fn} {values})))))\n      (begin\n        (global.set $wisp-used (i32.add (take-copy-steps) (i32.sub wisp-budget (global.get $wisp-steps))))\n        (value-case r\n          ((failure why) (err {rt} (list u8) (string-to-bytes why)))\n          (else (match ({check} r)\n            ((ok x) (ok {rt} (list u8) x))\n            ((err expected) (err {rt} (list u8) (string-to-bytes \"{blame}\")))))))))))",
        m = module_ident(module),
        n = module_ident(name),
        params = params.join(" "),
        values = values.join(" "),
    );
    // each export's helpers are numbered from 1, so name them by the export too
    let tag = format!("{}--{}", module_ident(module), module_ident(name));
    Ok(tag_helpers(
        &format!("{}\n\n{export}\n", b.helpers.join("\n\n")),
        &tag,
    ))
}

pub(crate) fn module_ident(s: &str) -> String {
    s.chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || c == '-' {
                c
            } else {
                '_'
            }
        })
        .collect()
}

/// The step report for a module the package shares besides its entry (one copy per
/// module): the same counter, under that module's own interface.
pub(crate) fn steps_export_shared(module: &str) -> String {
    format!(
        "(export \"wisp:module/{module}.wisp-pkg-steps--{m}\" (fn wisp-steps-used--{m} () s32 (global.get $wisp-used)))\n",
        m = module_ident(module)
    )
}

/// The package's step report: the steps the last export call used.
pub(crate) fn steps_export(module: &str) -> String {
    format!(
        "(global $wisp-used s32 mut 0)\n(export \"wisp:module/{module}.wisp-pkg-steps--{m}\" (fn wisp-steps-used--{m} () s32 (global.get $wisp-used)))\n",
        m = module_ident(module)
    )
}

/// The actor's side of one contracted provide: the typed import of the package's export
/// (under a unique name, `wisp-pkg--<m>--<f>`, which composition links to
/// `wisp:module/<m>.<f>`) and a caller taking Wisp values. The caller checks each argument
/// against its contract (blaming the caller), passes the interpreter's remaining steps as
/// the budget, adds the steps the package used to the interpreter's own count, and turns
/// the result back into a value, or the package's error into a failure.
pub(crate) fn contract_caller(
    module: &str,
    records: &Records,
    name: &str,
    contract: &Form,
) -> Result<String, String> {
    let (result, args) = arrow(module, name, contract)?;
    let tag = format!("{}--{}", module_ident(module), module_ident(name));
    let import = format!("wisp-pkg--{tag}");
    let mut b = Boundary::new(module, records, Side::Actor);
    let mut params = vec!["(wisp-budget s32)".to_string()];
    let mut checks = Vec::new();
    for (i, a) in args.iter().enumerate() {
        params.push(format!("(a{i} {})", b.contract_type(a)?));
        checks.push(b.wisp_check(a)?);
    }
    let rt = b.contract_type(result)?;
    let back = b.wisp_value(result, "x")?;
    let names: Vec<String> = (0..args.len()).map(|i| format!("a{i}")).collect();
    let mut body = format!(
        "(let (r ({import} (i32.sub (global.get $step-limit) (global.get $steps)) {args}))\n        (begin\n          (global.set $steps (i32.add (global.get $steps) (wisp-pkg-steps--{m})))\n          (match r\n            ((ok x) {back})\n            ((err why) (failure (string-from-bytes why))))))",
        args = names.join(" "),
        m = module_ident(module),
    );
    for (i, (a, check)) in args.iter().zip(&checks).enumerate().rev() {
        body = format!(
            "(match ({check} (list-get args {i}))\n      ((ok a{i}) {body})\n      ((err expected) (failure \"{module}/{name}: argument {} must be {}\")))",
            i + 1,
            contract_text(a)
        );
    }
    let caller = format!(
        "(import wisp:module/{module} {import} ({params}) (result {rt} (list u8)))\n(fn wisp-call--{tag} ((args (list value))) value\n  (if (i32.ne (list-len args) {n}) (failure \"wrong number of arguments\")\n    {body}))",
        params = params.join(" "),
        n = args.len()
    );
    Ok(tag_helpers(
        &format!("{}\n\n{caller}\n", b.helpers.join("\n\n")),
        &format!("caller-{tag}"),
    ))
}

/// The start export for one module a package registers (its entry, or a module it shares):
/// runs the module's start (`wisp-init--<m>`: its required modules', then its own value
/// defines) under the caller's budget, so require runs a compiled module's top level when it
/// binds it, as the interpreter runs a module's when it loads it (ivo, lux; 0330). It answers
/// the start's failure as an err; a later call's start is then a no-op.
pub(crate) fn start_export(module: &str) -> String {
    format!(
        "(export \"wisp:module/{module}.wisp-pkg-start--{m}\" (fn wisp-export-start--{m} ((wisp-budget s32)) (result s32 (list u8))\n  (begin\n    (wisp-start)\n    (global.set $wisp-steps wisp-budget)\n    (start-heap)\n    (let (r (limited (wisp-init--{m})))\n      (begin\n        (global.set $wisp-used (i32.add (take-copy-steps) (i32.sub wisp-budget (global.get $wisp-steps))))\n        (value-case r ((failure why) (err s32 (list u8) (string-to-bytes why))) (else (ok s32 (list u8) 0))))))))\n",
        m = module_ident(module)
    )
}

/// The actor's side of [`start_export`]: the import, and `wisp-start--<m>`, which calls it
/// with the interpreter's remaining steps, counts the steps it used, and answers nil or the
/// start's failure.
pub(crate) fn start_caller(module: &str) -> String {
    format!(
        "(import wisp:module/{module} wisp-pkg-start--{m} ((wisp-budget s32)) (result s32 (list u8)))\n(fn wisp-start--{m} () value\n  (let (r (wisp-pkg-start--{m} (i32.sub (global.get $step-limit) (global.get $steps))))\n    (begin\n      (global.set $steps (i32.add (global.get $steps) (wisp-pkg-steps--{m})))\n      (match r\n        ((ok x) (nil))\n        ((err why) (failure (string-from-bytes why)))))))\n",
        m = module_ident(module)
    )
}

/// The steps-used import for one compiled module, once per module.
pub(crate) fn steps_import(module: &str) -> String {
    format!(
        "(import wisp:module/{module} wisp-pkg-steps--{m} () s32)\n",
        m = module_ident(module)
    )
}
