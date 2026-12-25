//! `granite run`: call an export of a module `granite compile` wrote. The interface
//! embedded in the module says what types its arguments have.

use std::path::Path;

use anyhow::{Context, Result, anyhow, bail};
use pack::abi::Value;
use pack::types::{Arena, Function, Type};
use wasmtime::{Instance, Store};

use crate::{call_pack, instantiate, read_slots, slots};

pub(crate) fn run_package(path: &Path, func: &str, args: &[String], deps: &[String]) -> Result<()> {
    let (mut store, instance) = instantiate(path, deps)?;
    let interface = embedded_interface(&mut store, &instance)
        .with_context(|| format!("{} was not written by `granite compile`", path.display()))?;
    let exports = exports(&interface);
    let (_, sig) = exports
        .iter()
        .find(|(name, _)| name == func)
        .ok_or_else(|| {
            let mut all = String::new();
            for (name, sig) in &exports {
                all.push_str(&format!("\n  {}", signature(name, sig)));
            }
            anyhow!("no export '{func}' in {}; it has:{all}", path.display())
        })?;

    if sig.params.len() != args.len() {
        bail!(
            "'{func}' takes {} argument{}, got {}: {}",
            sig.params.len(),
            if sig.params.len() == 1 { "" } else { "s" },
            args.len(),
            signature(func, sig)
        );
    }
    let mut values = Vec::with_capacity(args.len());
    for (param, raw) in sig.params.iter().zip(args) {
        let value = parse_argument(&param.ty, raw)
            .with_context(|| format!("argument '{}' of {}", param.name, signature(func, sig)))?;
        values.push(value);
    }
    // A single argument crosses as itself, any other number as a tuple.
    let input = match values.len() {
        1 => values.remove(0),
        _ => Value::Tuple(values),
    };

    match call_pack(&mut store, &instance, func, &input)? {
        Value::String(s) => println!("{s}"),
        other => println!("{}", show(&other)),
    }
    Ok(())
}

/// The interface metadata the module carries, by its `__pack_types` export.
fn embedded_interface(store: &mut Store<()>, instance: &Instance) -> Result<Arena> {
    let types = instance
        .get_typed_func::<(i32, i32), i32>(&mut *store, "__pack_types")
        .context("no __pack_types export")?;
    let slots = slots(store, instance)?;
    types.call(&mut *store, (slots, slots + 4))?;
    let bytes = read_slots(store, instance, slots)?;
    pack::decode_metadata(&bytes).map_err(|e| anyhow!("cannot read its interface: {e}"))
}

/// Each export's wasm name and signature. An export of a named interface is called
/// `interface.function`; a plain one is under the interface "exports".
fn exports(interface: &Arena) -> Vec<(String, &Function)> {
    interface
        .children
        .iter()
        .filter(|section| section.name == "exports")
        .flat_map(|section| &section.children)
        .flat_map(|iface| {
            iface.functions.iter().map(|f| {
                let name = match iface.name.as_str() {
                    "exports" => f.name.clone(),
                    qualified => format!("{qualified}.{}", f.name),
                };
                (name, f)
            })
        })
        .collect()
}

/// `add(a: s32, b: s32) -> s32`
fn signature(name: &str, sig: &Function) -> String {
    let params: Vec<String> = sig
        .params
        .iter()
        .map(|p| format!("{}: {}", p.name, type_name(&p.ty)))
        .collect();
    let result = match sig.results.first() {
        Some(ty) => format!(" -> {}", type_name(ty)),
        None => String::new(),
    };
    format!("{name}({}){result}", params.join(", "))
}

fn type_name(ty: &Type) -> String {
    let list = |types: &[Type]| types.iter().map(type_name).collect::<Vec<_>>().join(", ");
    match ty {
        Type::List(t) => format!("list<{}>", type_name(t)),
        Type::Option(t) => format!("option<{}>", type_name(t)),
        Type::Result { ok, err } => format!("result<{}, {}>", type_name(ok), type_name(err)),
        Type::Tuple(ts) => format!("tuple<{}>", list(ts)),
        Type::Ref(path) => path.to_string(),
        Type::Value => "any".to_string(),
        scalar => format!("{scalar:?}").to_lowercase(),
    }
}

/// A command-line argument as a value of the type the export declares.
fn parse_argument(ty: &Type, raw: &str) -> Result<Value> {
    fn number<T: std::str::FromStr>(raw: &str, ty: &str) -> Result<T> {
        raw.parse().map_err(|_| {
            let an = if ty.starts_with(['s', 'f']) {
                "an"
            } else {
                "a"
            };
            anyhow!("'{raw}' is not {an} {ty}")
        })
    }
    let name = type_name(ty);
    Ok(match ty {
        Type::U8 => Value::U8(number(raw, &name)?),
        Type::U16 => Value::U16(number(raw, &name)?),
        Type::U32 => Value::U32(number(raw, &name)?),
        Type::U64 => Value::U64(number(raw, &name)?),
        Type::S32 => Value::S32(number(raw, &name)?),
        Type::S64 => Value::S64(number(raw, &name)?),
        Type::F32 => Value::F32(number(raw, &name)?),
        Type::F64 => Value::F64(number(raw, &name)?),
        Type::Bool => match raw {
            "true" => Value::Bool(true),
            "false" => Value::Bool(false),
            _ => bail!("'{raw}' is not a bool: write true or false"),
        },
        Type::String => Value::String(raw.to_string()),
        _ => bail!(
            "it is a {name}, and `granite run` takes only numbers, bools and strings; \
             export a function that builds the value and call that"
        ),
    })
}

/// A result, written as `granite eval` writes it: `(some 42)`, `(point 3 "p")`.
fn show(value: &Value) -> String {
    let form = |head: &str, values: &[Value]| {
        let mut parts: Vec<String> = values.iter().map(show).collect();
        if !head.is_empty() {
            parts.insert(0, head.to_string());
        }
        format!("({})", parts.join(" "))
    };
    match value {
        Value::Bool(b) => b.to_string(),
        Value::U8(n) => n.to_string(),
        Value::U16(n) => n.to_string(),
        Value::U32(n) => n.to_string(),
        Value::U64(n) => n.to_string(),
        Value::S32(n) => n.to_string(),
        Value::S64(n) => n.to_string(),
        Value::F32(n) => n.to_string(),
        Value::F64(n) => n.to_string(),
        Value::String(s) => format!("{s:?}"),
        Value::List { items, .. } | Value::Tuple(items) => form("", items),
        Value::Option { value: None, .. } => "(none)".to_string(),
        Value::Option { value: Some(v), .. } => format!("(some {})", show(v)),
        Value::Result { value: Ok(v), .. } => format!("(ok {})", show(v)),
        Value::Result { value: Err(v), .. } => format!("(err {})", show(v)),
        Value::Record { type_name, fields } => {
            let values: Vec<Value> = fields.iter().map(|(_, v)| v.clone()).collect();
            form(type_name, &values)
        }
        Value::Variant {
            case_name, payload, ..
        } => form(case_name, payload),
        other => format!("{other:?}"),
    }
}
