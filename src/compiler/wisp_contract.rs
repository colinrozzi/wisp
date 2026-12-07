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
//! The contract language here is the part with a Pack type: s32 s64 bool string (list c).
//! bytes, option, result, tuple and records come next; `or`, lambdas, maps and symbols
//! never compile (an `or` has no Pack type outside a variant).

use super::*;

/// The Granite type for a contract, or why it has none (yet).
pub(crate) fn contract_type(c: &SExpr) -> Result<String, String> {
    match c {
        SExpr::Sym(s, _) => match s.as_str() {
            "s32" | "s64" | "bool" | "string" => Ok(s.clone()),
            "bytes" => Err("bytes contracts aren't in the compiled boundary yet".into()),
            other => Err(format!(
                "contract {other} has no Pack type in the compiled boundary"
            )),
        },
        SExpr::List(v, _) => match v.first() {
            Some(SExpr::Sym(h, _)) if h == "list" && v.len() == 2 => {
                Ok(format!("(list {})", contract_type(&v[1])?))
            }
            Some(SExpr::Sym(h, _)) if h == "or" => Err(
                "an (or ...) contract has no Pack type outside a variant: interpreted only".into(),
            ),
            Some(SExpr::Sym(h, _)) if matches!(h.as_str(), "option" | "result" | "tuple") => Err(
                format!("({h} ...) contracts aren't in the compiled boundary yet"),
            ),
            _ => Err(format!("contract {c:?} isn't in the compiled boundary")),
        },
        _ => Err(format!("contract {c:?} isn't in the compiled boundary")),
    }
}

/// Granite code turning `expr` (of the contract's Granite type) into a Wisp value.
fn to_value(c: &SExpr, expr: &str, fresh: &mut usize) -> Result<String, String> {
    Ok(match c {
        SExpr::Sym(s, _) => match s.as_str() {
            "s32" => format!("(integer {expr})"),
            "s64" => format!("(wide-integer {expr})"),
            "bool" => format!("(boolean (if {expr} 1 0))"),
            "string" => format!("(text {expr})"),
            _ => return Err(format!("contract {s}")),
        },
        SExpr::List(v, _) => {
            // (list c): each element converted, as a typed list of the element's type
            *fresh += 1;
            let n = *fresh;
            let elem = to_value(&v[1], &format!("(list-get xs{n} i{n})"), fresh)?;
            format!(
                "(sequence (wisp-map-{n} {expr} 0 (list-new value)))\n;;@helper\n(fn wisp-map-{n} ((xs{n} (list {t})) (i{n} s32) (out (list value))) (list value)\n  (if (i32.ge_s i{n} (list-len xs{n})) out\n    (wisp-map-{n} xs{n} (i32.add i{n} 1) (list-push out {elem}))))\n;;@end",
                t = contract_type(&v[1])?
            )
        }
        _ => return Err(format!("contract {c:?}")),
    })
}

/// Granite code checking a Wisp value `v` against the contract and turning it into the
/// contract's Granite type: `(ok x)` in an `(option T)`-like shape is avoided by giving
/// each check its own function answering `(result T string)`.
fn from_value(c: &SExpr, fresh: &mut usize, helpers: &mut Vec<String>) -> Result<String, String> {
    *fresh += 1;
    let n = *fresh;
    let t = contract_type(c)?;
    let name = format!("wisp-check-{n}");
    let body = match c {
        SExpr::Sym(s, _) => match s.as_str() {
            "s32" => "(value-case v ((integer x) (ok s32 string x)) (else (err s32 string \"s32\")))".to_string(),
            "s64" => "(value-case v ((wide-integer x) (ok s64 string x)) ((integer x) (ok s64 string (i64.extend_i32_s x))) (else (err s64 string \"s64\")))".to_string(),
            "bool" => "(value-case v ((boolean x) (ok bool string (i32.ne x 0))) (else (err bool string \"bool\")))".to_string(),
            "string" => "(value-case v ((text x) (ok string string x)) (else (err string string \"string\")))".to_string(),
            _ => return Err(format!("contract {s} can't be checked yet")),
        },
        SExpr::List(v, _) => {
            let elem = from_value(&v[1], fresh, helpers)?;
            let et = contract_type(&v[1])?;
            let walk = format!("wisp-walk-{n}");
            helpers.push(format!(
                "(fn {walk} ((items (list value)) (i s32) (out (list {et}))) (result (list {et}) string)\n  (if (i32.ge_s i (list-len items)) (ok (list {et}) string out)\n    (match ({elem} (list-get items i))\n      ((ok x) ({walk} items (i32.add i 1) (list-push out x)))\n      ((err why) (err (list {et}) string why)))))"
            ));
            format!(
                "(value-case v ((sequence items) ({walk} items 0 (list-new {et}))) ((typed-list ty items) ({walk} items 0 (list-new {et}))) (else (err (list {et}) string \"(list {})\")))",
                contract_text(&v[1])
            )
        }
        _ => return Err(format!("contract {c:?}")),
    };
    helpers.push(format!(
        "(fn {name} ((v value)) (result {t} string)\n  {body})"
    ));
    Ok(name)
}

fn contract_text(c: &SExpr) -> String {
    match c {
        SExpr::Sym(s, _) => s.clone(),
        SExpr::List(v, _) => format!(
            "({})",
            v.iter().map(contract_text).collect::<Vec<_>>().join(" ")
        ),
        _ => "?".into(),
    }
}

/// The export for one contracted provide: `(export "wisp:module/<module>.<name>" (fn ...))`
/// and its helpers. `target_fn` is the compiled function (taking Wisp values).
pub(crate) fn contract_export(
    module: &str,
    name: &str,
    contract: &SExpr,
    target_fn: &str,
) -> Result<String, String> {
    let parts = match contract {
        SExpr::List(v, _) if matches!(v.first(), Some(SExpr::Sym(h, _)) if h == "->") => &v[1..],
        _ => {
            return Err(format!(
                "{module}/{name}: a provide's contract is (-> arg ... result)"
            ));
        }
    };
    let (result, args) = parts.split_last().ok_or("(->) needs a result")?;
    let mut fresh = 0usize;
    let mut helpers = Vec::new();
    let mut params = vec!["(wisp-budget s32)".to_string()];
    let mut values = Vec::new();
    for (i, a) in args.iter().enumerate() {
        let t =
            contract_type(a).map_err(|e| format!("{module}/{name}: argument {}: {e}", i + 1))?;
        params.push(format!("(a{i} {t})"));
        let conv = to_value(a, &format!("a{i}"), &mut fresh)?;
        // helper fns generated inline by to_value are split out
        let (expr, more) = split_helpers(&conv);
        helpers.extend(more);
        values.push(expr);
    }
    let rt = contract_type(result).map_err(|e| format!("{module}/{name}: result: {e}"))?;
    let check = from_value(result, &mut fresh, &mut helpers)?;
    let blame = format!(
        "{module}/{name} returned a value its contract {} doesn't admit",
        contract_text(result)
    );
    let export = format!(
        "(export \"wisp:module/{module}.wisp-pkg--{m}--{n}\" (fn wisp-export-{m}--{n} ({params}) (result {rt} string)\n  (begin\n    (wisp-start)\n    (global.set $wisp-steps wisp-budget)\n    (let (r ({target_fn} {values}))\n      (begin\n        (global.set $wisp-used (i32.sub wisp-budget (global.get $wisp-steps)))\n        (value-case r\n          ((failure why) (err {rt} string why))\n          (else (match ({check} r)\n            ((ok x) (ok {rt} string x))\n            ((err expected) (err {rt} string \"{blame}\"))))))))))",
        m = module_ident(module),
        n = module_ident(name),
        params = params.join(" "),
        values = values.join(" "),
    );
    // each export's helpers are numbered from 1, so name them by the export too
    let tag = format!("{}--{}", module_ident(module), module_ident(name));
    let text = format!("{}\n\n{export}\n", helpers.join("\n\n"));
    Ok(text
        .replace("wisp-map-", &format!("wisp-map-{tag}-"))
        .replace("wisp-check-", &format!("wisp-check-{tag}-"))
        .replace("wisp-walk-", &format!("wisp-walk-{tag}-")))
}

fn module_ident(s: &str) -> String {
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

/// Split helper functions that to_value wrote between `;;@helper` and `;;@end` out of an
/// expression.
fn split_helpers(conv: &str) -> (String, Vec<String>) {
    let mut expr = String::new();
    let mut helpers = Vec::new();
    let mut rest = conv;
    while let Some(i) = rest.find("\n;;@helper\n") {
        expr.push_str(&rest[..i]);
        let after = &rest[i + "\n;;@helper\n".len()..];
        let j = after.find("\n;;@end").unwrap_or(after.len());
        helpers.push(after[..j].to_string());
        rest = after.get(j + "\n;;@end".len()..).unwrap_or("");
    }
    expr.push_str(rest);
    (expr, helpers)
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
    name: &str,
    contract: &SExpr,
) -> Result<String, String> {
    let parts = match contract {
        SExpr::List(v, _) if matches!(v.first(), Some(SExpr::Sym(h, _)) if h == "->") => &v[1..],
        _ => {
            return Err(format!(
                "{module}/{name}: a provide's contract is (-> arg ... result)"
            ));
        }
    };
    let (result, args) = parts.split_last().ok_or("(->) needs a result")?;
    let tag = format!("{}--{}", module_ident(module), module_ident(name));
    let import = format!("wisp-pkg--{tag}");
    let mut fresh = 0usize;
    let mut helpers = Vec::new();
    let mut params = vec!["(wisp-budget s32)".to_string()];
    let mut checks = Vec::new();
    for (i, a) in args.iter().enumerate() {
        params.push(format!("(a{i} {})", contract_type(a)?));
        checks.push(from_value(a, &mut fresh, &mut helpers)?);
    }
    let rt = contract_type(result)?;
    let back = to_value(result, "x", &mut fresh)?;
    let (back, more) = split_helpers(&back);
    helpers.extend(more);
    let names: Vec<String> = (0..args.len()).map(|i| format!("a{i}")).collect();
    let mut body = format!(
        "(let (r ({import} (i32.sub (global.get $step-limit) (global.get $steps)) {args}))\n        (begin\n          (global.set $steps (i32.add (global.get $steps) (wisp-pkg-steps--{m})))\n          (match r\n            ((ok x) {back})\n            ((err why) (failure why)))))",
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
        "(import wisp:module/{module} {import} ({params}) (result {rt} string))\n(fn wisp-call--{tag} ((args (list value))) value\n  (if (i32.ne (list-len args) {n}) (failure \"wrong number of arguments\")\n    {body}))",
        params = params.join(" "),
        n = args.len()
    );
    let text = format!("{}\n\n{caller}\n", helpers.join("\n\n"));
    let ctag = format!("caller-{tag}");
    Ok(text
        .replace("wisp-map-", &format!("wisp-map-{ctag}-"))
        .replace("wisp-check-", &format!("wisp-check-{ctag}-"))
        .replace("wisp-walk-", &format!("wisp-walk-{ctag}-")))
}

/// The steps-used import for one compiled module, once per module.
pub(crate) fn steps_import(module: &str) -> String {
    format!(
        "(import wisp:module/{module} wisp-pkg-steps--{m} () s32)\n",
        m = module_ident(module)
    )
}
