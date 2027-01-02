//! Reads compiled Wisp with Wisp's own reader, `wisp/interpreter/reader.wisp`: the one a
//! session uses, compiled to wasm (`read-module.wisp`) and run here. So there is one
//! definition of Wisp's syntax, and a module reads the same compiled as interpreted.
//! Granite's tokenizer reads Granite only.

use crate::interpreter::{FrontendSession, SourceReader};
use anyhow::{Result, anyhow, bail};
use pack::abi::Value as PackValue;
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Slot {
    pub name: String,
    pub key: String,
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct LetEntry {
    pub slot: Slot,
    pub annotation: Option<Form>,
    pub initializer: Form,
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct MatchArm {
    pub pattern: Form,
    pub body: Form,
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Control {
    If {
        test: Box<Form>,
        yes: Box<Form>,
        no: Box<Form>,
    },
    Begin(Vec<Form>),
    Lambda {
        params: Vec<Slot>,
        body: Vec<Form>,
    },
    Let {
        bindings: Vec<LetEntry>,
        body: Vec<Form>,
    },
    Match {
        subject: Box<Form>,
        arms: Vec<MatchArm>,
    },
    Cond {
        clauses: Vec<Form>,
        call: Vec<Form>,
    },
    Invalid(String),
}

// Positional lists are confined to the reader ABI. Reject malformed
// payloads here, before name lookup, capture analysis or emission.
fn slot(form: Form) -> Result<Slot> {
    let Form::Local { name, key } = form else {
        bail!("expected resolved slot")
    };
    Ok(Slot { name, key })
}

fn group(form: Form) -> Result<Vec<Form>> {
    let Form::List(items) = form else {
        bail!("expected a binder or arm list")
    };
    Ok(items)
}

fn let_entry(form: Form) -> Result<LetEntry> {
    let mut parts = group(form)?.into_iter();
    let slot = slot(parts.next().ok_or_else(|| anyhow!("empty binding"))?)?;
    let annotation = match parts.len() {
        1 => None,
        3 if matches!(parts.next(),Some(Form::Sym(s)) if s==":") => parts.next(),
        _ => bail!("invalid binding payload"),
    };
    let initializer = parts.next().ok_or_else(|| anyhow!("missing initializer"))?;
    Ok(LetEntry {
        slot,
        annotation,
        initializer,
    })
}

fn match_arm(form: Form) -> Result<MatchArm> {
    let [pattern, body]: [Form; 2] = group(form)?
        .try_into()
        .map_err(|_| anyhow!("invalid arm payload"))?;
    Ok(MatchArm { pattern, body })
}

/// A frontend node. Module bodies carry resolved slots. Granite runtime
/// declarations and quoted data keep their source names.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Form {
    Sym(String),
    Local {
        name: String,
        key: String,
    },
    Home {
        name: String,
        module: String,
    },
    Private {
        name: String,
        key: String,
    },
    Int {
        value: i64,
        ty: NumberType,
    },
    Float {
        value: f64,
        ty: NumberType,
    },
    Str(String),
    /// A string whose bytes aren't UTF-8, as "\xff".
    Bytes(Vec<u8>),
    Control(Control),
    List(Vec<Form>),
}

/// A number literal's type. An integer literal with no suffix is an s32 until something
/// else is expected of it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum NumberType {
    S32,
    S64,
    U8,
    U16,
    U32,
    U64,
    F32,
    F64,
}

impl NumberType {
    /// Its name in Wisp, which is also a literal's suffix.
    pub fn name(self) -> &'static str {
        match self {
            NumberType::S32 => "s32",
            NumberType::S64 => "s64",
            NumberType::U8 => "u8",
            NumberType::U16 => "u16",
            NumberType::U32 => "u32",
            NumberType::U64 => "u64",
            NumberType::F32 => "f32",
            NumberType::F64 => "f64",
        }
    }
}

/// Read a Wisp source file into its top-level forms, with the reader that is beside
/// `runtime` (`runtime.wisp`). Forms have no places: only a read error says where.
pub(crate) fn read_forms(path: &Path, runtime: &Path) -> std::result::Result<Vec<Form>, String> {
    let name = path.display().to_string();
    let text = fs::read_to_string(path).map_err(|e| format!("{name}: {e}"))?;
    let failed = |e: anyhow::Error| format!("{name}: the Wisp reader failed: {e:#}");
    let answer = reader(&runtime.with_file_name("read-module.wisp"))
        .and_then(|reader| reader.read(&text))
        .map_err(failed)?;
    decode_forms(path, &text, answer)
}

fn decode_forms(
    path: &Path,
    text: &str,
    answer: PackValue,
) -> std::result::Result<Vec<Form>, String> {
    let name = path.display().to_string();
    let failed = |e: anyhow::Error| format!("{name}: the Wisp reader failed: {e:#}");
    match answer {
        PackValue::Result { value: Ok(v), .. } => forms(*v).map_err(failed),
        PackValue::Result { value: Err(e), .. } => {
            Err(read_error(*e, text, &name).map_err(failed)?)
        }
        other => Err(failed(unexpected(&other))),
    }
}

pub(crate) fn frontend(runtime: &Path) -> std::result::Result<FrontendSession, String> {
    reader(&runtime.with_file_name("read-module.wisp"))
        .and_then(|r| r.session())
        .map_err(|e| e.to_string())
}

impl FrontendSession {
    pub(crate) fn dependencies(
        &mut self,
        path: &Path,
        text: &str,
    ) -> std::result::Result<Vec<Form>, String> {
        let value = self
            .call("read-requires", &PackValue::String(text.into()))
            .map_err(|e| e.to_string())?;
        decode_forms(path, text, value)
    }

    pub(crate) fn expand(
        &mut self,
        path: &Path,
        text: &str,
        providers: Vec<Vec<String>>,
    ) -> std::result::Result<Vec<Form>, String> {
        use pack::abi::ValueType;
        let rows = providers
            .into_iter()
            .map(|row| PackValue::List {
                elem_type: ValueType::String,
                items: row.into_iter().map(PackValue::String).collect(),
            })
            .collect();
        let input = PackValue::Tuple(vec![
            PackValue::String(text.into()),
            PackValue::List {
                elem_type: ValueType::List(Box::new(ValueType::String)),
                items: rows,
            },
        ]);
        let value = self
            .call("read-linked", &input)
            .map_err(|e| e.to_string())?;
        decode_forms(path, text, value)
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
    let dir = std::env::temp_dir().join(format!("wisp-compiler-reader-{}", std::process::id()));
    let wasm = granite::compile(source, &dir.join("reader"), Default::default())
        .and_then(|built| Ok(fs::read(built.wasm)?));
    let _ = fs::remove_dir_all(&dir);
    let reader = Arc::new(SourceReader::from_wasm(&wasm?)?);
    readers.insert(source.to_path_buf(), reader.clone());
    Ok(reader)
}

fn unexpected(value: &PackValue) -> anyhow::Error {
    anyhow!("unexpected answer {value:?}")
}

fn forms(list: PackValue) -> Result<Vec<Form>> {
    match list {
        PackValue::List { items, .. } => items.into_iter().map(form).collect(),
        other => Err(unexpected(&other)),
    }
}

/// One `form` of read-module.wisp.
fn form(value: PackValue) -> Result<Form> {
    let PackValue::Variant {
        case_name, payload, ..
    } = value
    else {
        return Err(unexpected(&value));
    };
    let mut parts = payload.into_iter();
    Ok(match (case_name.as_str(), parts.next(), parts.next()) {
        ("form-local", Some(PackValue::String(name)), Some(PackValue::String(key))) => {
            Form::Local { name, key }
        }
        ("form-home", Some(PackValue::String(name)), Some(PackValue::String(module))) => {
            Form::Home { name, module }
        }
        ("form-private", Some(PackValue::String(name)), Some(PackValue::String(key))) => {
            Form::Private { name, key }
        }
        ("form-name", Some(PackValue::String(name)), None) if !name.is_empty() => Form::Sym(name),
        ("form-text", Some(PackValue::List { items, .. }), None) => {
            let bytes = items
                .into_iter()
                .map(|b| match b {
                    PackValue::U8(b) => Ok(b),
                    other => Err(unexpected(&other)),
                })
                .collect::<Result<Vec<u8>>>()?;
            match String::from_utf8(bytes) {
                Ok(text) => Form::Str(text),
                Err(e) => Form::Bytes(e.into_bytes()),
            }
        }
        ("form-integer", Some(PackValue::S64(value)), Some(PackValue::String(ty))) => Form::Int {
            value,
            ty: number_type(&ty)?,
        },
        ("form-float", Some(PackValue::F64(value)), Some(PackValue::String(ty))) => Form::Float {
            value,
            ty: number_type(&ty)?,
        },
        ("form-cond", Some(clauses), Some(call)) => {
            let clauses = forms(clauses)?;
            let call = forms(call)?;
            if clauses.is_empty() || clauses.first() != call.first() || clauses.len() != call.len()
            {
                bail!("invalid cond alternatives");
            }
            Form::Control(Control::Cond { clauses, call })
        }
        ("form-invalid", Some(PackValue::String(message)), None) => {
            Form::Control(Control::Invalid(message))
        }
        ("form-if", Some(items), None) => {
            let [test, yes, no]: [Form; 3] = forms(items)?
                .try_into()
                .map_err(|_| anyhow!("invalid branch payload"))?;
            Form::Control(Control::If {
                test: Box::new(test),
                yes: Box::new(yes),
                no: Box::new(no),
            })
        }
        ("form-begin", Some(items), None) => Form::Control(Control::Begin(forms(items)?)),
        (kind @ ("form-lambda" | "form-let" | "form-match"), Some(items), None) => {
            let mut parts = forms(items)?.into_iter();
            let first = Box::new(
                parts
                    .next()
                    .ok_or_else(|| anyhow!("empty {kind} payload"))?,
            );
            let body: Vec<_> = parts.collect();
            if body.is_empty() {
                bail!("missing {kind} body")
            }
            Form::Control(match kind {
                "form-lambda" => Control::Lambda {
                    params: group(*first)?
                        .into_iter()
                        .map(slot)
                        .collect::<Result<_>>()?,
                    body,
                },
                "form-let" => Control::Let {
                    bindings: group(*first)?
                        .into_iter()
                        .map(let_entry)
                        .collect::<Result<_>>()?,
                    body,
                },
                _ => Control::Match {
                    subject: first,
                    arms: body.into_iter().map(match_arm).collect::<Result<_>>()?,
                },
            })
        }
        ("form-list", Some(items), None) => Form::List(forms(items)?),
        (case, ..) => bail!("unexpected form {case}"),
    })
}

/// The type read-module.wisp names, "" for an integer literal with no suffix.
fn number_type(name: &str) -> Result<NumberType> {
    Ok(match name {
        "" => NumberType::S32,
        "s64" => NumberType::S64,
        "u8" => NumberType::U8,
        "u16" => NumberType::U16,
        "u32" => NumberType::U32,
        "u64" => NumberType::U64,
        "f32" => NumberType::F32,
        "f64" => NumberType::F64,
        _ => bail!("unexpected number type {name}"),
    })
}

/// The reader's `unreadable` as an error that shows the line, laid out as Granite's own.
/// Its message starts with the place, which the error says itself.
fn read_error(value: PackValue, text: &str, file: &str) -> Result<String> {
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
    if *line == 0 {
        return Ok(message.clone());
    }
    let place = format!("line {line}, column {column}: ");
    let message = message.strip_prefix(&place).unwrap_or(message);
    let (line, column) = (*line as usize, *column as usize);
    let source = text.lines().nth(line.saturating_sub(1));
    // The reader counts bytes, and an editor characters.
    let column = source
        .and_then(|l| l.get(..column.saturating_sub(1)))
        .map_or(column, |l| l.chars().count() + 1);
    let mut out = format!("error: {message}\n  --> {file}:{line}:{column}\n");
    if let Some(source) = source {
        let gutter = " ".repeat(line.to_string().len());
        let caret = " ".repeat(column.saturating_sub(1));
        out.push_str(&format!(
            "{gutter} |\n{line} | {source}\n{gutter} | {caret}^\n"
        ));
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn linked_control_nodes_preserve_data_and_scopes() {
        use Control::*;
        use Form::{Control as Node, List, Local};
        let runtime = Path::new(env!("CARGO_MANIFEST_DIR")).join("../interpreter/runtime.wisp");
        let mut reader = frontend(&runtime).unwrap();
        let forms = reader
            .expand(
                Path::new("nodes.wisp"),
                r#"
          (module nodes
            (define (f x) (let (x x) (begin (if x (match x (_ x)) '(if x)))))
            (define g (lambda (x) (let ((x x)) (begin (if x (match x (_ x)) '(if x))))))
            (define q (quasiquote (if (unquote (if true 1 2)))))
            (define typed (let (x : s32 4) x)))
        "#,
                vec![],
            )
            .unwrap();
        let List(module) = &forms[0] else { panic!() };
        let rhs = |i: usize| match &module[i] {
            List(xs) => &xs[2],
            _ => panic!(),
        };
        assert_eq!(rhs(2), rhs(3));
        let Node(Lambda { params, body }) = rhs(2) else {
            panic!()
        };
        let Node(Let { bindings, body }) = &body[0] else {
            panic!()
        };
        let entry = &bindings[0];
        assert!(entry.annotation.is_none());
        assert_ne!(entry.slot.key, params[0].key);
        assert!(matches!(&entry.initializer, Local {key,..} if key == &params[0].key));
        let Node(Begin(block)) = &body[0] else {
            panic!()
        };
        let Node(If { test, yes, no }) = &block[0] else {
            panic!()
        };
        assert!(matches!(&**test, Local {key,..} if key == &entry.slot.key));
        let Node(Match { subject, arms }) = yes.as_ref() else {
            panic!()
        };
        assert_eq!(subject, test);
        assert!(matches!(&arms[0].pattern, Form::Sym(name) if name == "_"));
        assert_eq!(arms[0].body, **test);
        let Node(Let { bindings, .. }) = rhs(5) else {
            panic!()
        };
        assert!(matches!(&bindings[0].annotation, Some(Form::Sym(name)) if name == "s32"));
        let List(quoted) = no.as_ref() else { panic!() };
        assert!(matches!(quoted[1], List(_)));
        let List(template) = rhs(4) else { panic!() };
        let List(data) = &template[1] else { panic!() };
        let List(comma) = &data[1] else { panic!() };
        assert!(matches!(comma[1], Node(If { .. })));
    }
}
