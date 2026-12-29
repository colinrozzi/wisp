//! Reads compiled Wisp with Wisp's own reader, `wisp/interpreter/reader.wisp`: the one a
//! session uses, compiled to wasm (`read-module.wisp`) and run here. So there is one
//! definition of Wisp's syntax, and a module reads the same compiled as interpreted.
//! Granite's tokenizer reads Granite only.

use super::*;
use crate::interpreter::SourceReader;
use pack::abi::Value as PackValue;
use std::sync::{Arc, Mutex};

/// Read a Wisp source file into its top-level forms, with the reader that is beside
/// `runtime` (`runtime.wisp`). Forms have no places: only a read error says where.
pub(crate) fn read_forms(path: &Path, runtime: &Path) -> std::result::Result<Vec<SExpr>, String> {
    let name = path.display().to_string();
    let text = fs::read_to_string(path).map_err(|e| format!("{name}: {e}"))?;
    let failed = |e: anyhow::Error| format!("{name}: the Wisp reader failed: {e:#}");
    let answer = reader(&runtime.with_file_name("read-module.wisp"))
        .and_then(|reader| reader.read(&text))
        .map_err(failed)?;
    match answer {
        PackValue::Result { value: Ok(v), .. } => forms(*v).map_err(failed),
        PackValue::Result { value: Err(e), .. } => {
            Err(read_error(*e, &text).map_err(failed)?.format(&text, &name))
        }
        other => Err(failed(unexpected(&other))),
    }
}

/// Refuse `name`, which no module defines, unless it is one of the runtime's own functions:
/// the session's own answer, from the code it looks names up with (`runtime` as in
/// [`read_forms`]).
pub(crate) fn check_builtin(name: &str, runtime: &Path) -> std::result::Result<(), String> {
    let why = reader(&runtime.with_file_name("read-module.wisp"))
        .and_then(|reader| reader.unknown_name(name))
        .map_err(|e| format!("{name}: the Wisp reader failed: {e:#}"))?;
    if why.is_empty() { Ok(()) } else { Err(why) }
}

/// The compiled reader, built from `source` the first time this process needs it.
fn reader(source: &Path) -> Result<Arc<SourceReader>> {
    static READERS: Mutex<BTreeMap<PathBuf, Arc<SourceReader>>> = Mutex::new(BTreeMap::new());
    let mut readers = READERS.lock().unwrap_or_else(|e| e.into_inner());
    if let Some(reader) = readers.get(source) {
        return Ok(reader.clone());
    }
    // The lock is held, so one build at a time uses this process's directory.
    let dir = std::env::temp_dir().join(format!("granite-wisp-reader-{}", std::process::id()));
    let wasm = compile(source, &dir.join("reader"), EmitOptions::default())
        .and_then(|built| Ok(fs::read(built.wasm)?));
    let _ = fs::remove_dir_all(&dir);
    let reader = Arc::new(SourceReader::from_wasm(&wasm?)?);
    readers.insert(source.to_path_buf(), reader.clone());
    Ok(reader)
}

fn unexpected(value: &PackValue) -> anyhow::Error {
    anyhow!("unexpected answer {value:?}")
}

fn forms(list: PackValue) -> Result<Vec<SExpr>> {
    match list {
        PackValue::List { items, .. } => items.into_iter().map(form).collect(),
        other => Err(unexpected(&other)),
    }
}

/// One `form` of read-module.wisp.
fn form(value: PackValue) -> Result<SExpr> {
    let PackValue::Variant {
        case_name, payload, ..
    } = value
    else {
        return Err(unexpected(&value));
    };
    let span = Span::dummy();
    let mut parts = payload.into_iter();
    Ok(match (case_name.as_str(), parts.next(), parts.next()) {
        ("form-name", Some(PackValue::String(name)), None) if !name.is_empty() => {
            SExpr::Sym(name, span)
        }
        ("form-text", Some(PackValue::List { items, .. }), None) => {
            let bytes = items
                .into_iter()
                .map(|b| match b {
                    PackValue::U8(b) => Ok(b),
                    other => Err(unexpected(&other)),
                })
                .collect::<Result<Vec<u8>>>()?;
            match String::from_utf8(bytes) {
                Ok(text) => SExpr::Str(text, span),
                Err(e) => SExpr::Bytes(e.into_bytes(), span),
            }
        }
        ("form-integer", Some(PackValue::S64(value)), Some(PackValue::String(ty))) => SExpr::Int {
            value,
            ty: number_type(&ty)?,
            span,
        },
        ("form-float", Some(PackValue::F64(value)), Some(PackValue::String(ty))) => SExpr::Float {
            value,
            ty: number_type(&ty)?,
            span,
        },
        ("form-list", Some(items), None) => SExpr::List(forms(items)?, span),
        (case, ..) => bail!("unexpected form {case}"),
    })
}

/// A number's type. An integer literal with no suffix ("") is an s32 until something else
/// is expected of it, as in Granite.
fn number_type(name: &str) -> Result<Type> {
    Ok(match name {
        "" => Type::S32,
        "s64" => Type::S64,
        "u8" => Type::U8,
        "u16" => Type::U16,
        "u32" => Type::U32,
        "u64" => Type::U64,
        "f32" => Type::F32,
        "f64" => Type::F64,
        _ => bail!("unexpected number type {name}"),
    })
}

/// The reader's `unreadable` as an error that shows the line. Its message starts with the
/// place, which the error says itself.
fn read_error(value: PackValue, text: &str) -> Result<CompileError> {
    let PackValue::Record { fields, .. } = &value else {
        return Err(unexpected(&value));
    };
    let [
        (_, PackValue::S32(line)),
        (_, PackValue::S32(column)),
        (_, PackValue::String(message)),
    ] = fields.as_slice()
    else {
        return Err(unexpected(&value));
    };
    let place = format!("line {line}, column {column}: ");
    let message = message.strip_prefix(&place).unwrap_or(message);
    let (line, column) = (*line as usize, *column as usize);
    // The reader counts bytes, and a span characters.
    let before = text
        .split('\n')
        .nth(line.saturating_sub(1))
        .and_then(|l| l.get(..column.saturating_sub(1)))
        .map_or(column, |l| l.chars().count() + 1);
    Ok(CompileError::new(message, Span::new(line, before, 1)))
}
