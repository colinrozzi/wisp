//! Validate CGRF input before the export glue decodes it.
//!
//! The decoders in codegen.rs read the input at offsets the declared type
//! implies, trusting it to be exactly what Pack's encoder would produce for a
//! value of that type. Nothing checked that: a value of another type decoded
//! as garbage, and one whose lengths didn't match read past the input into the
//! rest of guest memory (wisp #183 follow-up, ticket a3fce7c623e8; lux, 12-06).
//! So every export with parameters first runs the validator generated here,
//! and returns its error status (-1), with an error text, if the input is not
//!
//! - a CGRF v3 buffer whose header, node headers and payloads all lie inside
//!   the input, with nothing after the last node;
//! - a tree: every node reached from the root exactly once, none left over.
//!   That rules out cycles and shared nodes and keeps validation linear. The
//!   order is free, as for Pack's own decoder: Pack's encoder writes children
//!   first, Granite's writes the root first, and both reach exports (Granite
//!   modules call each other's exports directly);
//! - of the declared type all the way down: each node's kind, payload length
//!   and embedded type tags, a record's field count, a variant's tag, a
//!   string's UTF-8.
//!
//! Names (a record's or variant's type name, field and case names) must be
//! UTF-8, as Pack requires, but are never compared: the decoders go by
//! position and tag.
//!
//! Generated as WAT: a header scan that builds a table of node offsets, then
//! one function per type (`$__cgrf_v.<type>`) and one per type tag
//! (`$__cgrf_t.<type>`), which recurse as the type does.
//!
//! Second, the decoders' reads are checked too (`checked_reads`): every load
//! in a decode section goes through a helper that refuses an address outside
//! the input, so a validator bug can't turn back into a read past it (lux's
//! condition 1). An export answers -1; an import result traps, since the host
//! is trusted and a typed import has no error to give.

use super::{Function, Import, RecordDef, Type, VariantDef};
use std::collections::{BTreeMap, HashMap, HashSet};

/// The most nodes an input may have (Pack's own limit is 10M).
pub(crate) const MAX_NODES: u32 = 1 << 22;
/// The deepest a value may nest. Only recursive types reach it; others stop at
/// their own static depth.
pub(crate) const MAX_DEPTH: u32 = 512;

const KIND_BOOL: u8 = 0x01;
const KIND_S32: u8 = 0x02;
const KIND_S64: u8 = 0x03;
const KIND_F32: u8 = 0x04;
const KIND_F64: u8 = 0x05;
const KIND_STRING: u8 = 0x06;
const KIND_LIST: u8 = 0x07;
const KIND_VARIANT: u8 = 0x08;
const KIND_RECORD: u8 = 0x09;
const KIND_OPTION: u8 = 0x0A;
const KIND_TUPLE: u8 = 0x0B;
const KIND_U8: u8 = 0x0C;
const KIND_U16: u8 = 0x0D;
const KIND_U32: u8 = 0x0E;
const KIND_U64: u8 = 0x0F;
const KIND_RESULT: u8 = 0x14;
const KIND_ARRAY: u8 = 0x15;

/// A WAT-safe name for a type, unique per type.
pub(crate) fn mangle(ty: &Type) -> String {
    match ty {
        Type::Int => super::contract_only(),
        Type::S32 => "s32".into(),
        Type::S64 => "s64".into(),
        Type::F32 => "f32".into(),
        Type::F64 => "f64".into(),
        Type::U8 => "u8".into(),
        Type::U16 => "u16".into(),
        Type::U32 => "u32".into(),
        Type::U64 => "u64".into(),
        Type::Bool => "bool".into(),
        Type::Str => "string".into(),
        Type::Any | Type::Resource(_) | Type::Borrow(_) => "any".into(),
        Type::Record(name) => format!("R.{}", sanitize(name)),
        Type::Variant(name) => format!("V.{}", sanitize(name)),
        Type::List(t) => format!("l.{}.", mangle(t)),
        Type::Option(t) => format!("o.{}.", mangle(t)),
        Type::Result(t, e) => format!("r.{}.{}.", mangle(t), mangle(e)),
        Type::Tuple(ts) => {
            let parts: Vec<String> = ts.iter().map(mangle).collect();
            format!("t{}.{}.", ts.len(), parts.join("."))
        }
    }
}

/// Escaped rather than replaced: `ok?` and `ok!` are different types, and each
/// needs its own validator and codec.
fn sanitize(name: &str) -> String {
    name.chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || "-_".contains(c) {
                c.to_string()
            } else {
                format!("${:x}$", c as u32)
            }
        })
        .collect()
}

/// The node kind and payload width of a fixed-width scalar.
fn scalar(ty: &Type) -> Option<(u8, u32)> {
    match ty {
        Type::Bool => Some((KIND_BOOL, 1)),
        Type::U8 => Some((KIND_U8, 1)),
        Type::U16 => Some((KIND_U16, 2)),
        Type::S32 => Some((KIND_S32, 4)),
        Type::U32 => Some((KIND_U32, 4)),
        Type::F32 => Some((KIND_F32, 4)),
        Type::S64 => Some((KIND_S64, 8)),
        Type::U64 => Some((KIND_U64, 8)),
        Type::F64 => Some((KIND_F64, 8)),
        _ => None,
    }
}

/// Types decoded structurally only: anything well-formed passes.
fn opaque(ty: &Type) -> bool {
    matches!(ty, Type::Any | Type::Resource(_) | Type::Borrow(_))
}

/// The most compound levels (list, option, result, tuple, record, variant) a
/// type crossing a package boundary may nest. The codec is generated per type,
/// and a nested level keeps its locals on the codec stack (`$enc_tuple_sp`,
/// 0xB000-0xBFFF): at most one frame of at most `CODEC_FRAME` bytes a level, so
/// 4 KB holds 170 levels. Outside a variant a value can't go deeper than its
/// type: the validator ties its shape to the type, and recursive records are
/// refused (lux, #184). A recursive variant can, so each variant's codec makes
/// sure of its own room (cgrf_variant.rs).
pub(crate) const MAX_CODEC_LEVELS: usize = 128;
/// The most one level puts on the codec stack.
pub(crate) const CODEC_FRAME: usize = 24;

/// How many compound levels `ty` nests, or why it can't cross a package
/// boundary: nested past `MAX_CODEC_LEVELS`, an `any` or a resource (neither
/// has a CGRF node of its own), or a record that contains itself (the codec
/// unrolls a record's fields, so it would never finish generating). A variant
/// counts as one level: its codec is a function (cgrf_variant.rs), so it may
/// contain itself, and its payloads are checked on their own.
pub(crate) fn codec_levels(
    ty: &Type,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
) -> Result<usize, String> {
    let mut levels = Levels {
        records,
        variants,
        checked: HashSet::new(),
    };
    within_limit(levels.of(ty, &mut Vec::new())?)
}

fn within_limit(levels: usize) -> Result<usize, String> {
    if levels > MAX_CODEC_LEVELS {
        return Err(format!(
            "a type nested {levels} levels deep can't cross a package boundary (at most {MAX_CODEC_LEVELS})"
        ));
    }
    Ok(levels)
}

struct Levels<'a> {
    records: &'a HashMap<String, RecordDef>,
    variants: &'a HashMap<String, VariantDef>,
    /// the variants whose payloads are checked, or being checked
    checked: HashSet<String>,
}

impl Levels<'_> {
    /// `path` holds the records `ty` is nested in, up to the closest variant.
    fn of(&mut self, ty: &Type, path: &mut Vec<String>) -> Result<usize, String> {
        let inside = match ty {
            Type::List(t) | Type::Option(t) => self.of(t, path)?,
            Type::Result(t, e) => self.of(t, path)?.max(self.of(e, path)?),
            Type::Tuple(ts) => self.deepest(ts, path)?,
            Type::Record(name) => {
                if path.contains(name) {
                    return Err(format!(
                        "a recursive type can't cross a package boundary: {name} contains itself"
                    ));
                }
                let fields: Vec<Type> = self
                    .records
                    .get(name)
                    .map(|d| d.fields.iter().map(|f| f.ty.clone()).collect())
                    .unwrap_or_default();
                path.push(name.clone());
                let n = self.deepest(&fields, path)?;
                path.pop();
                n
            }
            Type::Variant(name) => {
                if self.checked.insert(name.clone())
                    && let Some(def) = self.variants.get(name)
                {
                    for case in &def.cases {
                        within_limit(self.deepest(&case.payload, &mut Vec::new())?)?;
                    }
                }
                0
            }
            Type::Any => {
                return Err(
                    "an `any` crosses a package boundary only as the one parameter or the whole result, not inside another type or among several parameters"
                        .into(),
                );
            }
            Type::Resource(name) => {
                return Err(format!(
                    "the resource or capability {name} can't cross a package boundary"
                ));
            }
            Type::Borrow(inner) => return self.of(inner, path),
            _ => return Ok(0),
        };
        Ok(inside + 1)
    }

    fn deepest(&mut self, ts: &[Type], path: &mut Vec<String>) -> Result<usize, String> {
        let mut most = 0;
        for t in ts {
            most = most.max(self.of(t, path)?);
        }
        Ok(most)
    }
}

/// Why a function with these types can't be called across a package boundary,
/// or Ok. An `any` is a whole CGRF buffer: fine as the result, and as the one
/// parameter where `any_param` says so.
fn check_signature<'t>(
    params: impl ExactSizeIterator<Item = &'t Type>,
    result: &Type,
    any_param: bool,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
) -> Result<(), String> {
    let any_param = any_param && params.len() == 1;
    for ty in params {
        if !(any_param && matches!(ty, Type::Any)) {
            codec_levels(ty, records, variants)?;
        }
    }
    if !matches!(result, Type::Any) {
        codec_levels(result, records, variants)?;
    }
    Ok(())
}

/// Why `func` can't be exported, or Ok.
pub(crate) fn check_export(
    func: &Function,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
) -> Result<(), String> {
    let params = func.params.iter().map(|p| &p.ty);
    check_signature(params, &func.return_type, true, records, variants)
}

/// Why `import` can't be called by name, or Ok (`raw-invoke` passes CGRF as it
/// is, whatever the declared types).
pub(crate) fn check_import(
    import: &Import,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
) -> Result<(), String> {
    let params = import.params.iter().map(|p| &p.ty);
    check_signature(params, &import.return_type, false, records, variants)
}

/// The parameter that may cross without an argument tuple around it, if there is one:
/// an only parameter that isn't itself a tuple. A bare tuple would read as the argument
/// tuple, so a tuple always crosses inside one, on both sides of a call.
pub(crate) fn bare_param<P>(params: &[P], ty: impl Fn(&P) -> &Type) -> Option<&P> {
    match params {
        [param] if !matches!(ty(param), Type::Tuple(_)) => Some(param),
        _ => None,
    }
}

/// The input type an export's validator checks its root against: the parameter that may
/// come bare, or the tuple of all of them.
pub(crate) fn params_type(params: &[Type]) -> Type {
    match bare_param(params, |ty| ty) {
        Some(ty) => ty.clone(),
        None => Type::Tuple(params.to_vec()),
    }
}

/// Collects every type the validators for `roots` need, by name.
pub(crate) struct Validators<'a> {
    records: &'a HashMap<String, RecordDef>,
    variants: &'a HashMap<String, VariantDef>,
    types: BTreeMap<String, Type>,
}

impl<'a> Validators<'a> {
    pub(crate) fn new(
        records: &'a HashMap<String, RecordDef>,
        variants: &'a HashMap<String, VariantDef>,
    ) -> Self {
        Self {
            records,
            variants,
            types: BTreeMap::new(),
        }
    }

    /// Add `ty` and every type inside it.
    pub(crate) fn add(&mut self, ty: &Type) {
        let name = mangle(ty);
        if self.types.contains_key(&name) {
            return;
        }
        self.types.insert(name, ty.clone());
        match ty {
            Type::List(t) | Type::Option(t) => self.add(t),
            Type::Result(t, e) => {
                self.add(t);
                self.add(e);
            }
            Type::Tuple(ts) => ts.iter().for_each(|t| self.add(t)),
            Type::Record(name) => {
                if let Some(def) = self.records.get(name) {
                    for f in &def.fields {
                        self.add(&f.ty);
                    }
                }
            }
            Type::Variant(name) => {
                if let Some(def) = self.variants.get(name) {
                    for case in &def.cases {
                        case.payload.iter().for_each(|t| self.add(t));
                    }
                }
            }
            _ => {}
        }
    }

    /// The runtime (header scan, table, UTF-8, the structural walk) and one
    /// validator and tag matcher per collected type.
    pub(crate) fn emit(&self, out: &mut String) {
        emit_runtime(out);
        for ty in self.types.values() {
            if !opaque(ty) {
                self.emit_validator(out, ty);
                self.emit_tag(out, ty);
            }
        }
    }

    fn emit_validator(&self, out: &mut String, ty: &Type) {
        let m = mangle(ty);
        out.push_str(&format!(
            "  (func $__cgrf_v.{m} (param $idx i32) (param $depth i32) (result i32)\n"
        ));
        out.push_str(
            "    (local $a i32) (local $q i32) (local $end i32) (local $cnt i32) (local $j i32) (local $tag i32)\n",
        );
        out.push_str("    local.get $idx\n    local.get $depth\n");
        out.push_str("    call $__cgrf_enter\n    i32.eqz\n    if\n      i32.const 0\n      return\n    end\n");
        out.push_str("    local.get $idx\n    call $__cgrf_off\n    local.set $a\n");
        out.push_str("    local.get $a\n    i32.const 8\n    i32.add\n    local.set $q\n");
        out.push_str("    local.get $q\n    local.get $a\n    i32.load offset=4\n    i32.add\n    local.set $end\n");
        let child = |t: &Type| {
            format!(
                "    local.get $depth\n    i32.const 1\n    i32.add\n    call $__cgrf_v.{}\n",
                mangle(t)
            )
        };
        match ty {
            _ if scalar(ty).is_some() => {
                let (kind, width) = scalar(ty).unwrap();
                expect_kind(out, kind);
                fail_unless(
                    out,
                    &format!(
                        "    local.get $end\n    local.get $q\n    i32.sub\n    i32.const {width}\n    i32.eq\n"
                    ),
                );
                if matches!(ty, Type::Bool) {
                    fail_unless(
                        out,
                        "    local.get $q\n    i32.load8_u\n    i32.const 1\n    i32.le_u\n",
                    );
                }
            }
            Type::Str => {
                expect_kind(out, KIND_STRING);
                need(out, 4);
                // the length prefix covers exactly the rest of the payload
                fail_unless(
                    out,
                    "    local.get $q\n    i32.load\n    local.get $end\n    local.get $q\n    i32.sub\n    i32.const 4\n    i32.sub\n    i32.eq\n",
                );
                fail_unless(
                    out,
                    "    local.get $q\n    i32.const 4\n    i32.add\n    local.get $end\n    local.get $q\n    i32.sub\n    i32.const 4\n    i32.sub\n    call $__cgrf_utf8\n",
                );
            }
            Type::List(elem) if super::codegen::cgrf_array_width(elem).is_some() => {
                let width = super::codegen::cgrf_array_width(elem).unwrap();
                let (tag, _) = scalar(elem).unwrap();
                expect_kind(out, KIND_ARRAY);
                need(out, 5);
                fail_unless(
                    out,
                    &format!(
                        "    local.get $q\n    i32.load8_u\n    i32.const {tag}\n    i32.eq\n"
                    ),
                );
                out.push_str("    local.get $q\n    i32.load offset=1\n    local.set $cnt\n");
                out.push_str("    local.get $q\n    i32.const 5\n    i32.add\n    local.set $q\n");
                // cnt elements of `width` bytes fill the rest exactly (no overflow: cnt is bounded first)
                fail_unless(
                    out,
                    &format!(
                        "    local.get $cnt\n    local.get $end\n    local.get $q\n    i32.sub\n    i32.const {width}\n    i32.div_u\n    i32.le_u\n"
                    ),
                );
                fail_unless(
                    out,
                    &format!(
                        "    local.get $cnt\n    i32.const {width}\n    i32.mul\n    local.get $end\n    local.get $q\n    i32.sub\n    i32.eq\n"
                    ),
                );
            }
            Type::List(elem) => {
                expect_kind(out, KIND_LIST);
                self.match_tag(out, elem);
                need(out, 4);
                out.push_str("    local.get $q\n    i32.load\n    local.set $cnt\n");
                out.push_str("    local.get $q\n    i32.const 4\n    i32.add\n    local.set $q\n");
                children_fill(out);
                out.push_str(
                    "    i32.const 0\n    local.set $j\n    block $done\n      loop $each\n",
                );
                out.push_str("        local.get $j\n        local.get $cnt\n        i32.ge_u\n        br_if $done\n");
                out.push_str("        local.get $q\n        local.get $j\n        i32.const 2\n        i32.shl\n        i32.add\n        i32.load\n");
                out.push_str(&indent(&child(elem), 4));
                out.push_str("        i32.eqz\n        if\n          i32.const 0\n          return\n        end\n");
                out.push_str("        local.get $j\n        i32.const 1\n        i32.add\n        local.set $j\n        br $each\n      end\n    end\n");
            }
            Type::Option(inner) => {
                expect_kind(out, KIND_OPTION);
                self.match_tag(out, inner);
                need(out, 1);
                out.push_str("    local.get $q\n    i32.load8_u\n    local.set $tag\n");
                out.push_str("    local.get $q\n    i32.const 1\n    i32.add\n    local.set $q\n");
                out.push_str("    local.get $tag\n    i32.eqz\n    if\n");
                out.push_str("      local.get $q\n      local.get $end\n      i32.ne\n      if\n        i32.const 0\n        return\n      end\n");
                out.push_str("    else\n");
                fail_unless(out, "    local.get $tag\n    i32.const 1\n    i32.eq\n");
                fail_unless(
                    out,
                    "    local.get $end\n    local.get $q\n    i32.sub\n    i32.const 4\n    i32.eq\n",
                );
                out.push_str("    local.get $q\n    i32.load\n");
                out.push_str(&child(inner));
                out.push_str("    i32.eqz\n    if\n      i32.const 0\n      return\n    end\n");
                out.push_str("    end\n");
            }
            Type::Result(ok, err) => {
                expect_kind(out, KIND_RESULT);
                self.match_tag(out, ok);
                self.match_tag(out, err);
                // [tag:u32][has-payload:u8][child:u32]: a Granite result always carries one
                fail_unless(
                    out,
                    "    local.get $end\n    local.get $q\n    i32.sub\n    i32.const 9\n    i32.eq\n",
                );
                fail_unless(
                    out,
                    "    local.get $q\n    i32.load8_u offset=4\n    i32.const 1\n    i32.eq\n",
                );
                out.push_str("    local.get $q\n    i32.load\n    local.set $tag\n");
                out.push_str("    local.get $q\n    i32.load offset=5\n    local.set $cnt\n");
                out.push_str(
                    "    local.get $tag\n    i32.eqz\n    if (result i32)\n      local.get $cnt\n",
                );
                out.push_str(&indent(&child(ok), 2));
                out.push_str("    else\n      local.get $tag\n      i32.const 1\n      i32.eq\n      if (result i32)\n        local.get $cnt\n");
                out.push_str(&indent(&child(err), 4));
                out.push_str("      else\n        i32.const 0\n      end\n    end\n");
                out.push_str("    i32.eqz\n    if\n      i32.const 0\n      return\n    end\n");
            }
            Type::Tuple(ts) => {
                expect_kind(out, KIND_TUPLE);
                fail_unless(
                    out,
                    &format!(
                        "    local.get $end\n    local.get $q\n    i32.sub\n    i32.const {}\n    i32.eq\n",
                        4 + 4 * ts.len()
                    ),
                );
                fail_unless(
                    out,
                    &format!(
                        "    local.get $q\n    i32.load\n    i32.const {}\n    i32.eq\n",
                        ts.len()
                    ),
                );
                for (i, t) in ts.iter().enumerate() {
                    out.push_str(&format!(
                        "    local.get $q\n    i32.load offset={}\n",
                        4 + 4 * i
                    ));
                    out.push_str(&child(t));
                    out.push_str("    i32.eqz\n    if\n      i32.const 0\n      return\n    end\n");
                }
            }
            Type::Record(name) => {
                let fields: Vec<Type> = self
                    .records
                    .get(name)
                    .map(|d| d.fields.iter().map(|f| f.ty.clone()).collect())
                    .unwrap_or_default();
                expect_kind(out, KIND_RECORD);
                skip_name(out);
                need(out, 4);
                fail_unless(
                    out,
                    &format!(
                        "    local.get $q\n    i32.load\n    i32.const {}\n    i32.eq\n",
                        fields.len()
                    ),
                );
                out.push_str("    local.get $q\n    i32.const 4\n    i32.add\n    local.set $q\n");
                for _ in &fields {
                    skip_name(out);
                }
                fail_unless(
                    out,
                    &format!(
                        "    local.get $end\n    local.get $q\n    i32.sub\n    i32.const {}\n    i32.eq\n",
                        4 * fields.len()
                    ),
                );
                for (i, t) in fields.iter().enumerate() {
                    out.push_str(&format!(
                        "    local.get $q\n    i32.load offset={}\n",
                        4 * i
                    ));
                    out.push_str(&child(t));
                    out.push_str("    i32.eqz\n    if\n      i32.const 0\n      return\n    end\n");
                }
            }
            Type::Variant(name) => {
                let cases: Vec<Vec<Type>> = self
                    .variants
                    .get(name)
                    .map(|d| d.cases.iter().map(|c| c.payload.clone()).collect())
                    .unwrap_or_default();
                expect_kind(out, KIND_VARIANT);
                skip_name(out); // type name
                skip_name(out); // case name
                need(out, 8);
                out.push_str("    local.get $q\n    i32.load\n    local.set $tag\n");
                out.push_str("    local.get $q\n    i32.load offset=4\n    local.set $cnt\n");
                out.push_str("    local.get $q\n    i32.const 8\n    i32.add\n    local.set $q\n");
                children_fill(out);
                for (k, payload) in cases.iter().enumerate() {
                    out.push_str(&format!(
                        "    local.get $tag\n    i32.const {k}\n    i32.eq\n    if\n"
                    ));
                    out.push_str(&format!("      local.get $cnt\n      i32.const {}\n      i32.ne\n      if\n        i32.const 0\n        return\n      end\n", payload.len()));
                    for (i, t) in payload.iter().enumerate() {
                        out.push_str(&format!(
                            "      local.get $q\n      i32.load offset={}\n",
                            4 * i
                        ));
                        out.push_str(&indent(&child(t), 2));
                        out.push_str("      i32.eqz\n      if\n        i32.const 0\n        return\n      end\n");
                    }
                    out.push_str("      i32.const 1\n      return\n    end\n");
                }
                // a tag no case has
                out.push_str("    i32.const 0\n    return\n");
            }
            _ => unreachable!("opaque types use $__cgrf_v.any"),
        }
        out.push_str("    i32.const 1\n  )\n");
    }

    /// `$q` past a type tag matching `ty`, or fail.
    fn match_tag(&self, out: &mut String, ty: &Type) {
        let call = if opaque(ty) {
            "    local.get $q\n    local.get $end\n    i32.const 0\n    call $__cgrf_skip_tag\n"
                .to_string()
        } else {
            format!(
                "    local.get $q\n    local.get $end\n    call $__cgrf_t.{}\n",
                mangle(ty)
            )
        };
        out.push_str(&call);
        out.push_str(
            "    local.tee $q\n    i32.eqz\n    if\n      i32.const 0\n      return\n    end\n",
        );
    }

    /// `$__cgrf_t.<type>(q, end)`: the address past a type tag at `q` that
    /// describes `ty` (names unchecked), or 0.
    fn emit_tag(&self, out: &mut String, ty: &Type) {
        let m = mangle(ty);
        out.push_str(&format!(
            "  (func $__cgrf_t.{m} (param $q i32) (param $end i32) (result i32)\n"
        ));
        let byte = |out: &mut String, b: u8| {
            out.push_str(&format!(
                "    local.get $q\n    local.get $end\n    i32.ge_u\n    if\n      i32.const 0\n      return\n    end\n    local.get $q\n    i32.load8_u\n    i32.const {b}\n    i32.ne\n    if\n      i32.const 0\n      return\n    end\n    local.get $q\n    i32.const 1\n    i32.add\n    local.set $q\n"
            ));
        };
        let sub = |out: &mut String, t: &Type| {
            if opaque(t) {
                out.push_str("    local.get $q\n    local.get $end\n    i32.const 0\n    call $__cgrf_skip_tag\n");
            } else {
                out.push_str(&format!(
                    "    local.get $q\n    local.get $end\n    call $__cgrf_t.{}\n",
                    mangle(t)
                ));
            }
            out.push_str(
                "    local.tee $q\n    i32.eqz\n    if\n      i32.const 0\n      return\n    end\n",
            );
        };
        let name = |out: &mut String| {
            out.push_str("    local.get $q\n    local.get $end\n    call $__cgrf_skip_name\n    local.tee $q\n    i32.eqz\n    if\n      i32.const 0\n      return\n    end\n");
        };
        match ty {
            _ if scalar(ty).is_some() => byte(out, scalar(ty).unwrap().0),
            Type::Str => byte(out, KIND_STRING),
            Type::List(t) => {
                byte(out, KIND_LIST);
                sub(out, t);
            }
            Type::Option(t) => {
                byte(out, KIND_OPTION);
                sub(out, t);
            }
            Type::Result(t, e) => {
                byte(out, KIND_RESULT);
                sub(out, t);
                sub(out, e);
            }
            Type::Tuple(ts) => {
                byte(out, KIND_TUPLE);
                out.push_str("    local.get $end\n    local.get $q\n    i32.sub\n    i32.const 4\n    i32.lt_u\n    if\n      i32.const 0\n      return\n    end\n");
                out.push_str(&format!("    local.get $q\n    i32.load\n    i32.const {}\n    i32.ne\n    if\n      i32.const 0\n      return\n    end\n", ts.len()));
                out.push_str("    local.get $q\n    i32.const 4\n    i32.add\n    local.set $q\n");
                for t in ts {
                    sub(out, t);
                }
            }
            Type::Record(_) => {
                byte(out, KIND_RECORD);
                name(out);
            }
            Type::Variant(_) => {
                byte(out, KIND_VARIANT);
                name(out);
            }
            _ => unreachable!("opaque types use $__cgrf_skip_tag"),
        }
        out.push_str("    local.get $q\n  )\n");
    }
}

fn indent(code: &str, by: usize) -> String {
    let pad = " ".repeat(by);
    code.lines().map(|l| format!("{pad}{l}\n")).collect()
}

/// Fail (return 0) unless the code leaves a nonzero i32.
fn fail_unless(out: &mut String, cond: &str) {
    out.push_str(cond);
    out.push_str("    i32.eqz\n    if\n      i32.const 0\n      return\n    end\n");
}

fn expect_kind(out: &mut String, kind: u8) {
    fail_unless(
        out,
        &format!("    local.get $a\n    i32.load8_u\n    i32.const {kind}\n    i32.eq\n"),
    );
}

/// Fail unless at least `n` payload bytes remain at `$q`.
fn need(out: &mut String, n: u32) {
    fail_unless(
        out,
        &format!(
            "    local.get $end\n    local.get $q\n    i32.sub\n    i32.const {n}\n    i32.ge_u\n"
        ),
    );
}

/// Skip a length-prefixed UTF-8 name at `$q`, checking it lies inside the payload.
fn skip_name(out: &mut String) {
    out.push_str("    local.get $q\n    local.get $end\n    call $__cgrf_skip_name\n    local.tee $q\n    i32.eqz\n    if\n      i32.const 0\n      return\n    end\n");
}

/// Fail unless `$cnt` child indices exactly fill the rest of the payload.
fn children_fill(out: &mut String) {
    fail_unless(
        out,
        "    local.get $cnt\n    local.get $end\n    local.get $q\n    i32.sub\n    i32.const 2\n    i32.shr_u\n    i32.le_u\n",
    );
    fail_unless(
        out,
        "    local.get $cnt\n    i32.const 2\n    i32.shl\n    local.get $end\n    local.get $q\n    i32.sub\n    i32.eq\n",
    );
}

/// The prologue an export with parameters runs before decoding: leaves 1 if
/// the input at `$in_ptr`/`$in_len` is a valid value of `ty`, else 0.
pub(crate) fn emit_check(out: &mut String, ty: &Type) {
    out.push_str("    ;; Validate the input before decoding it (cgrf_validate.rs)\n");
    out.push_str("    local.get $in_ptr\n    local.get $in_len\n    call $__cgrf_scan\n    if (result i32)\n");
    if opaque(ty) || matches!(ty, Type::Tuple(_)) {
        let v = if opaque(ty) {
            "any".to_string()
        } else {
            mangle(ty)
        };
        out.push_str(&format!(
            "      global.get $__cgrf_root\n      i32.const 0\n      call $__cgrf_v.{v}\n"
        ));
    } else {
        // This parameter (`bare_param`) may come bare or wrapped in a one-element tuple
        // (theater passes the arguments as a tuple); the decoder takes either.
        out.push_str(&format!(
            "      global.get $__cgrf_root\n      call $__cgrf_unwrap\n      if (result i32)\n        global.get $__cgrf_root\n        i32.const 0\n        call $__cgrf_enter\n        if (result i32)\n          global.get $__cgrf_wrapped\n          i32.const 1\n          call $__cgrf_v.{m}\n        else\n          i32.const 0\n        end\n      else\n        global.get $__cgrf_root\n        i32.const 0\n        call $__cgrf_v.{m}\n      end\n",
            m = mangle(ty)
        ));
    }
    // every node was reached: none left over
    out.push_str("      if (result i32)\n        global.get $__cgrf_seen\n        global.get $__cgrf_n\n        i32.eq\n      else\n        i32.const 0\n      end\n");
    out.push_str("    else\n      i32.const 0\n    end\n");
    out.push_str("    call $__cgrf_release\n");
    out.push_str(&format!("    i32.eqz\n    if\n{RETURN_REFUSED}    end\n"));
}

/// Why an export answers -1: its error text (Pack's ABI has a call that fails
/// write one, as a call that works writes its result).
const REFUSED: &str = "the input is not a valid value of the parameters' types";

/// `$__cgrf_refuse`: what an export does with input it won't take. It writes
/// `REFUSED` to the out slots, which would otherwise still hold the last call's
/// result, and gives the status to return. The text is static data, which
/// `__pack_free` ignores, so a refusal allocates nothing and a caller that
/// doesn't free the text leaks nothing. `place` puts bytes in static data and
/// returns their address.
pub(crate) fn emit_refuse(out: &mut String, place: impl FnOnce(&[u8]) -> u32) {
    let addr = place(REFUSED.as_bytes());
    let len = REFUSED.len();
    out.push_str(&format!(
        "  (func $__cgrf_refuse (param $out_ptr_ptr i32) (param $out_len_ptr i32) (result i32)\n    local.get $out_ptr_ptr\n    i32.const {addr}\n    i32.store\n    local.get $out_len_ptr\n    i32.const {len}\n    i32.store\n    i32.const -1\n  )\n"
    ));
}

/// Return from an export that refuses its input.
pub(crate) const RETURN_REFUSED: &str = "      local.get $out_ptr_ptr\n      local.get $out_len_ptr\n      call $__cgrf_refuse\n      return\n";

/// The loads a decode section may use: (instruction, width, result type).
const READS: &[(&str, u32, &str)] = &[
    ("i32.load", 4, "i32"),
    ("i32.load8_u", 1, "i32"),
    ("i32.load8_s", 1, "i32"),
    ("i32.load16_u", 2, "i32"),
    ("i32.load16_s", 2, "i32"),
    ("i64.load", 8, "i64"),
    ("f32.load", 4, "f32"),
    ("f64.load", 8, "f64"),
];

/// A decode section with every load (and `memory.copy`'s source) checked
/// against the input: `i32.load offset=9` becomes `i32.const 9 / i32.add /
/// call $__cgrf_rd.i32.load`. One kind of load stays as it is: the codec's own
/// stack of saved locals (`emit_codec_pop`), whose address is `$enc_tuple_sp`
/// plus or minus a constant, never anything from the input.
pub(crate) fn checked_reads(code: &str) -> String {
    let mut out = String::with_capacity(code.len() + code.len() / 4);
    // the address on the stack is $enc_tuple_sp, give or take constants
    let mut codec_stack = false;
    for line in code.lines() {
        let indent = &line[..line.len() - line.trim_start().len()];
        let mut words = line.split_whitespace();
        let op = words.next().unwrap_or("");
        let was_codec_stack = codec_stack;
        codec_stack = match op {
            "global.get" => line.trim() == "global.get $enc_tuple_sp",
            "i32.const" | "i32.add" | "i32.sub" => codec_stack,
            _ => false,
        };
        if was_codec_stack && READS.iter().any(|(name, _, _)| *name == op) {
            out.push_str(&format!("{indent};; codec stack, not input\n"));
            out.push_str(line);
            out.push('\n');
            continue;
        }
        if op == "memory.copy" {
            out.push_str(&format!("{indent}call $__cgrf_rd.memory.copy\n"));
            continue;
        }
        if READS.iter().any(|(name, _, _)| *name == op) {
            // align= is a hint only
            for off in words.filter_map(|w| w.strip_prefix("offset=")) {
                if off != "0" {
                    out.push_str(&format!("{indent}i32.const {off}\n{indent}i32.add\n"));
                }
            }
            out.push_str(&format!("{indent}call $__cgrf_rd.{op}\n"));
            continue;
        }
        out.push_str(line);
        out.push('\n');
    }
    out
}

fn emit_runtime(out: &mut String) {
    let helpers: String = READS
        .iter()
        .map(|(op, width, ty)| {
            format!(
                "  (func $__cgrf_rd.{op} (param $a i32) (result {ty})\n    local.get $a\n    i32.const {width}\n    call $__cgrf_in_range\n    if (result {ty})\n      local.get $a\n      {op}\n    else\n      {ty}.const 0\n    end\n  )\n"
            )
        })
        .collect();
    out.push_str(&format!(
        r#"  ;; ---- CGRF input validation (cgrf_validate.rs) ----
  (global $__cgrf_in (mut i32) (i32.const 0))
  (global $__cgrf_len (mut i32) (i32.const 0))
  (global $__cgrf_bad (mut i32) (i32.const 0))
  (global $__cgrf_tab (mut i32) (i32.const 0))
  (global $__cgrf_pad (mut i32) (i32.const 0))
  (global $__cgrf_n (mut i32) (i32.const 0))
  (global $__cgrf_root (mut i32) (i32.const 0))
  (global $__cgrf_seen (mut i32) (i32.const 0))
  (global $__cgrf_wrapped (mut i32) (i32.const 0))
  ;; Check the header and every node header, and record each node's offset.
  ;; 1 if the input is a CGRF v3 buffer whose nodes fill it exactly.
  (func $__cgrf_scan (param $p i32) (param $len i32) (result i32)
    (local $n i32) (local $i i32) (local $off i32) (local $pl i32) (local $t i32) (local $sz i32)
    i32.const 0
    global.set $__cgrf_seen
    ;; table entries keep a node's offset in 31 bits and its seen mark in the top one
    local.get $len
    i32.const 16
    i32.lt_u
    local.get $len
    i32.const 0x80000000
    i32.ge_u
    i32.or
    if
      i32.const 0
      return
    end
    local.get $p
    i32.load
    i32.const 0x46524743
    i32.ne
    if
      i32.const 0
      return
    end
    local.get $p
    i32.load16_u offset=4
    i32.const 3
    i32.ne
    if
      i32.const 0
      return
    end
    local.get $p
    i32.load offset=8
    local.tee $n
    i32.eqz
    if
      i32.const 0
      return
    end
    ;; each node takes at least its 8-byte header
    local.get $n
    local.get $len
    i32.const 16
    i32.sub
    i32.const 3
    i32.shr_u
    i32.gt_u
    local.get $n
    i32.const {MAX_NODES}
    i32.gt_u
    i32.or
    if
      i32.const 0
      return
    end
    local.get $p
    i32.load offset=12
    local.tee $i
    local.get $n
    i32.ge_u
    if
      i32.const 0
      return
    end
    local.get $i
    global.set $__cgrf_root
    i32.const 0
    local.set $i
    local.get $n
    i32.const 2
    i32.shl
    local.tee $sz
    call $__alloc
    local.set $t
    ;; A caller may place the input outside the heap (the test harnesses write it
    ;; at 0x1000), running past the heap's start. Never put the table over it.
    local.get $t
    local.get $p
    local.get $len
    i32.add
    i32.lt_u
    local.get $t
    local.get $sz
    i32.add
    local.get $p
    i32.gt_u
    i32.and
    if
      local.get $p
      local.get $len
      i32.add
      local.get $t
      i32.sub
      call $__alloc
      global.set $__cgrf_pad
      local.get $sz
      call $__alloc
      local.get $t
      call $__free
      local.set $t
    end
    local.get $t
    global.set $__cgrf_tab
    local.get $p
    global.set $__cgrf_in
    local.get $len
    global.set $__cgrf_len
    i32.const 0
    global.set $__cgrf_bad
    local.get $n
    global.set $__cgrf_n
    i32.const 16
    local.set $off
    block $bad
      block $done
        loop $each
          local.get $i
          local.get $n
          i32.ge_u
          br_if $done
          ;; the node header fits
          local.get $len
          local.get $off
          i32.sub
          i32.const 8
          i32.lt_u
          br_if $bad
          local.get $t
          local.get $i
          i32.const 2
          i32.shl
          i32.add
          local.get $off
          i32.store
          ;; and so does its payload
          local.get $p
          local.get $off
          i32.add
          i32.load offset=4
          local.tee $pl
          local.get $len
          local.get $off
          i32.sub
          i32.const 8
          i32.sub
          i32.gt_u
          br_if $bad
          local.get $off
          i32.const 8
          i32.add
          local.get $pl
          i32.add
          local.set $off
          local.get $i
          i32.const 1
          i32.add
          local.set $i
          br $each
        end
      end
      ;; nothing after the last node
      local.get $off
      local.get $len
      i32.eq
      return
    end
    i32.const 0
  )
  (func $__cgrf_release
    global.get $__cgrf_tab
    if
      global.get $__cgrf_tab
      call $__free
      i32.const 0
      global.set $__cgrf_tab
    end
    global.get $__cgrf_pad
    if
      global.get $__cgrf_pad
      call $__free
      i32.const 0
      global.set $__cgrf_pad
    end
  )
  ;; Node idx's address (idx < n, checked by $__cgrf_enter).
  (func $__cgrf_off (param $idx i32) (result i32)
    global.get $__cgrf_in
    global.get $__cgrf_tab
    local.get $idx
    i32.const 2
    i32.shl
    i32.add
    i32.load
    i32.const 0x7FFFFFFF
    i32.and
    i32.add
  )
  ;; Enter node idx: it exists, nothing has reached it before (so no cycle and
  ;; no sharing), and values nest at most MAX_DEPTH. Marks it seen.
  (func $__cgrf_enter (param $idx i32) (param $depth i32) (result i32)
    (local $e i32)
    local.get $idx
    global.get $__cgrf_n
    i32.ge_u
    local.get $depth
    i32.const {MAX_DEPTH}
    i32.ge_u
    i32.or
    if
      i32.const 0
      return
    end
    global.get $__cgrf_tab
    local.get $idx
    i32.const 2
    i32.shl
    i32.add
    local.tee $e
    i32.load
    i32.const 0x80000000
    i32.and
    if
      i32.const 0
      return
    end
    local.get $e
    local.get $e
    i32.load
    i32.const 0x80000000
    i32.or
    i32.store
    global.get $__cgrf_seen
    i32.const 1
    i32.add
    global.set $__cgrf_seen
    i32.const 1
  )
  ;; Is node idx a one-element tuple wrapping the argument? Sets $__cgrf_wrapped
  ;; to the child when it is.
  (func $__cgrf_unwrap (param $idx i32) (result i32)
    (local $a i32)
    local.get $idx
    call $__cgrf_off
    local.tee $a
    i32.load8_u
    i32.const {KIND_TUPLE}
    i32.ne
    if
      i32.const 0
      return
    end
    local.get $a
    i32.load offset=4
    i32.const 8
    i32.ne
    if
      i32.const 0
      return
    end
    local.get $a
    i32.load offset=8
    i32.const 1
    i32.ne
    if
      i32.const 0
      return
    end
    local.get $a
    i32.load offset=12
    global.set $__cgrf_wrapped
    i32.const 1
  )
  ;; 1 if the n bytes at p are UTF-8 (no overlong forms, surrogates, or past U+10FFFF).
  (func $__cgrf_utf8 (param $p i32) (param $n i32) (result i32)
    (local $i i32) (local $b i32) (local $c i32) (local $k i32) (local $lo i32) (local $hi i32)
    block $ok
      loop $each
        local.get $i
        local.get $n
        i32.ge_u
        br_if $ok
        local.get $p
        local.get $i
        i32.add
        i32.load8_u
        local.tee $b
        i32.const 0x80
        i32.lt_u
        if
          local.get $i
          i32.const 1
          i32.add
          local.set $i
          br $each
        end
        ;; continuation count, and the range the first continuation byte must be in
        i32.const 0x80
        local.set $lo
        i32.const 0xBF
        local.set $hi
        local.get $b
        i32.const 0xC2
        i32.lt_u
        if
          i32.const 0
          return
        end
        local.get $b
        i32.const 0xE0
        i32.lt_u
        if
          i32.const 1
          local.set $k
        else
          local.get $b
          i32.const 0xF0
          i32.lt_u
          if
            i32.const 2
            local.set $k
            local.get $b
            i32.const 0xE0
            i32.eq
            if
              i32.const 0xA0
              local.set $lo
            end
            local.get $b
            i32.const 0xED
            i32.eq
            if
              i32.const 0x9F
              local.set $hi
            end
          else
            local.get $b
            i32.const 0xF5
            i32.ge_u
            if
              i32.const 0
              return
            end
            i32.const 3
            local.set $k
            local.get $b
            i32.const 0xF0
            i32.eq
            if
              i32.const 0x90
              local.set $lo
            end
            local.get $b
            i32.const 0xF4
            i32.eq
            if
              i32.const 0x8F
              local.set $hi
            end
          end
        end
        ;; the continuation bytes are there
        local.get $n
        local.get $i
        i32.sub
        local.get $k
        i32.le_u
        if
          i32.const 0
          return
        end
        local.get $p
        local.get $i
        i32.add
        i32.load8_u offset=1
        local.tee $c
        local.get $lo
        i32.lt_u
        local.get $c
        local.get $hi
        i32.gt_u
        i32.or
        if
          i32.const 0
          return
        end
        local.get $i
        i32.const 2
        i32.add
        local.set $i
        block $tail
          loop $more
            local.get $k
            i32.const 1
            i32.sub
            local.tee $k
            i32.eqz
            br_if $tail
            local.get $p
            local.get $i
            i32.add
            i32.load8_u
            i32.const 0xC0
            i32.and
            i32.const 0x80
            i32.ne
            if
              i32.const 0
              return
            end
            local.get $i
            i32.const 1
            i32.add
            local.set $i
            br $more
          end
        end
        br $each
      end
    end
    i32.const 1
  )
  ;; The address past any well-formed type tag at q, or 0.
  (func $__cgrf_skip_tag (param $q i32) (param $end i32) (param $depth i32) (result i32)
    (local $t i32) (local $n i32)
    local.get $q
    local.get $end
    i32.ge_u
    local.get $depth
    i32.const 64
    i32.ge_u
    i32.or
    if
      i32.const 0
      return
    end
    local.get $q
    i32.load8_u
    local.set $t
    local.get $q
    i32.const 1
    i32.add
    local.set $q
    ;; scalars: bool s32 s64 f32 f64 string, u8 u16 u32 u64 s8 s16 char flags
    local.get $t
    i32.const 0x06
    i32.le_u
    local.get $t
    i32.const 0x01
    i32.ge_u
    i32.and
    local.get $t
    i32.const 0x0C
    i32.ge_u
    local.get $t
    i32.const 0x13
    i32.le_u
    i32.and
    i32.or
    if
      local.get $q
      return
    end
    ;; list option set: one tag
    local.get $t
    i32.const 0x07
    i32.eq
    local.get $t
    i32.const 0x0A
    i32.eq
    i32.or
    local.get $t
    i32.const 0x17
    i32.eq
    i32.or
    if
      local.get $q
      local.get $end
      local.get $depth
      i32.const 1
      i32.add
      call $__cgrf_skip_tag
      return
    end
    ;; result map: two
    local.get $t
    i32.const 0x14
    i32.eq
    local.get $t
    i32.const 0x16
    i32.eq
    i32.or
    if
      local.get $q
      local.get $end
      local.get $depth
      i32.const 1
      i32.add
      call $__cgrf_skip_tag
      local.tee $q
      i32.eqz
      if
        i32.const 0
        return
      end
      local.get $q
      local.get $end
      local.get $depth
      i32.const 1
      i32.add
      call $__cgrf_skip_tag
      return
    end
    ;; record variant: a name; tuple: a count of tags
    local.get $end
    local.get $q
    i32.sub
    i32.const 4
    i32.lt_u
    if
      i32.const 0
      return
    end
    local.get $q
    i32.load
    local.set $n
    local.get $q
    i32.const 4
    i32.add
    local.set $q
    local.get $t
    i32.const 0x08
    i32.eq
    local.get $t
    i32.const 0x09
    i32.eq
    i32.or
    if
      local.get $q
      i32.const 4
      i32.sub
      local.get $end
      call $__cgrf_skip_name
      return
    end
    local.get $t
    i32.const 0x0B
    i32.ne
    if
      i32.const 0
      return
    end
    block $done
      loop $each
        local.get $n
        i32.eqz
        br_if $done
        local.get $q
        local.get $end
        local.get $depth
        i32.const 1
        i32.add
        call $__cgrf_skip_tag
        local.tee $q
        i32.eqz
        if
          i32.const 0
          return
        end
        local.get $n
        i32.const 1
        i32.sub
        local.set $n
        br $each
      end
    end
    local.get $q
  )
  ;; The byte width of an array element tag, or 0 if it has none.
  (func $__cgrf_width (param $t i32) (result i32)
    local.get $t
    i32.const 0x01
    i32.eq
    local.get $t
    i32.const 0x0C
    i32.eq
    i32.or
    local.get $t
    i32.const 0x10
    i32.eq
    i32.or
    if
      i32.const 1
      return
    end
    local.get $t
    i32.const 0x0D
    i32.eq
    local.get $t
    i32.const 0x11
    i32.eq
    i32.or
    if
      i32.const 2
      return
    end
    local.get $t
    i32.const 0x02
    i32.eq
    local.get $t
    i32.const 0x04
    i32.eq
    i32.or
    local.get $t
    i32.const 0x0E
    i32.eq
    i32.or
    local.get $t
    i32.const 0x12
    i32.eq
    i32.or
    if
      i32.const 4
      return
    end
    local.get $t
    i32.const 0x03
    i32.eq
    local.get $t
    i32.const 0x05
    i32.eq
    i32.or
    local.get $t
    i32.const 0x0F
    i32.eq
    i32.or
    local.get $t
    i32.const 0x13
    i32.eq
    i32.or
    if
      i32.const 8
      return
    end
    i32.const 0
  )
  ;; Any well-formed value, of whatever type (for `any` and resources): each
  ;; kind's payload checked for size, its children walked in post-order.
  (func $__cgrf_v.any (param $idx i32) (param $depth i32) (result i32)
    (local $a i32) (local $k i32) (local $q i32) (local $end i32) (local $len i32) (local $cnt i32) (local $w i32) (local $j i32)
    local.get $idx
    local.get $depth
    call $__cgrf_enter
    i32.eqz
    if
      i32.const 0
      return
    end
    local.get $idx
    call $__cgrf_off
    local.tee $a
    i32.load8_u
    local.set $k
    local.get $a
    i32.const 8
    i32.add
    local.tee $q
    local.get $a
    i32.load offset=4
    local.tee $len
    i32.add
    local.set $end
    block $bad
      block $leaf
        ;; fixed-width scalars
        local.get $k
        call $__cgrf_width
        local.tee $w
        if
          ;; flags is 8 bytes like u64; arrays (0x15) are not scalars
          local.get $len
          local.get $w
          i32.ne
          br_if $bad
          local.get $k
          i32.const 0x01
          i32.eq
          if
            local.get $q
            i32.load8_u
            i32.const 1
            i32.gt_u
            br_if $bad
          end
          br $leaf
        end
        local.get $k
        i32.const 0x06
        i32.eq
        if
          local.get $len
          i32.const 4
          i32.lt_u
          br_if $bad
          local.get $q
          i32.load
          local.get $len
          i32.const 4
          i32.sub
          i32.ne
          br_if $bad
          local.get $q
          i32.const 4
          i32.add
          local.get $len
          i32.const 4
          i32.sub
          call $__cgrf_utf8
          i32.eqz
          br_if $bad
          br $leaf
        end
        local.get $k
        i32.const 0x15
        i32.eq
        if
          ;; array: [elem tag:u8][count:u32][data]
          local.get $len
          i32.const 5
          i32.lt_u
          br_if $bad
          local.get $q
          i32.load8_u
          call $__cgrf_width
          local.tee $w
          i32.eqz
          br_if $bad
          local.get $q
          i32.load offset=1
          local.tee $cnt
          local.get $len
          i32.const 5
          i32.sub
          local.get $w
          i32.div_u
          i32.gt_u
          br_if $bad
          local.get $cnt
          local.get $w
          i32.mul
          local.get $len
          i32.const 5
          i32.sub
          i32.ne
          br_if $bad
          br $leaf
        end
        ;; compound kinds: find the child indices, leaving them at $q..$end
        local.get $k
        i32.const 0x07
        i32.eq
        local.get $k
        i32.const 0x17
        i32.eq
        i32.or
        if
          ;; list set: [tag][count][children]
          local.get $q
          local.get $end
          i32.const 0
          call $__cgrf_skip_tag
          local.tee $q
          i32.eqz
          br_if $bad
          local.get $end
          local.get $q
          i32.sub
          i32.const 4
          i32.lt_u
          br_if $bad
          local.get $q
          i32.load
          local.set $cnt
          local.get $q
          i32.const 4
          i32.add
          local.set $q
        else
          local.get $k
          i32.const 0x16
          i32.eq
          if
            ;; map: [key tag][value tag][count][2 * count children]
            local.get $q
            local.get $end
            i32.const 0
            call $__cgrf_skip_tag
            local.tee $q
            i32.eqz
            br_if $bad
            local.get $q
            local.get $end
            i32.const 0
            call $__cgrf_skip_tag
            local.tee $q
            i32.eqz
            br_if $bad
            local.get $end
            local.get $q
            i32.sub
            i32.const 4
            i32.lt_u
            br_if $bad
            local.get $q
            i32.load
            local.tee $cnt
            i32.const 0x3FFFFFFF
            i32.gt_u
            br_if $bad
            local.get $cnt
            i32.const 1
            i32.shl
            local.set $cnt
            local.get $q
            i32.const 4
            i32.add
            local.set $q
          else
            local.get $k
            i32.const 0x0B
            i32.eq
            if
              ;; tuple: [count][children]
              local.get $len
              i32.const 4
              i32.lt_u
              br_if $bad
              local.get $q
              i32.load
              local.set $cnt
              local.get $q
              i32.const 4
              i32.add
              local.set $q
            else
              local.get $k
              i32.const 0x0A
              i32.eq
              local.get $k
              i32.const 0x14
              i32.eq
              i32.or
              if
                ;; option: [tag][has:u8][child?]; result: [tag][tag][case:u32][has:u8][child?]
                local.get $q
                local.get $end
                i32.const 0
                call $__cgrf_skip_tag
                local.tee $q
                i32.eqz
                br_if $bad
                local.get $k
                i32.const 0x14
                i32.eq
                if
                  local.get $q
                  local.get $end
                  i32.const 0
                  call $__cgrf_skip_tag
                  local.tee $q
                  i32.eqz
                  br_if $bad
                  local.get $end
                  local.get $q
                  i32.sub
                  i32.const 4
                  i32.lt_u
                  br_if $bad
                  local.get $q
                  i32.load
                  i32.const 1
                  i32.gt_u
                  br_if $bad
                  local.get $q
                  i32.const 4
                  i32.add
                  local.set $q
                end
                local.get $end
                local.get $q
                i32.sub
                i32.const 1
                i32.lt_u
                br_if $bad
                local.get $q
                i32.load8_u
                local.tee $cnt
                i32.const 1
                i32.gt_u
                br_if $bad
                local.get $q
                i32.const 1
                i32.add
                local.set $q
              else
                local.get $k
                i32.const 0x09
                i32.eq
                if
                  ;; record: [name][count][count names][count children]
                  local.get $q
                  local.get $end
                  call $__cgrf_skip_name
                  local.tee $q
                  i32.eqz
                  br_if $bad
                  local.get $end
                  local.get $q
                  i32.sub
                  i32.const 4
                  i32.lt_u
                  br_if $bad
                  local.get $q
                  i32.load
                  local.set $cnt
                  local.get $q
                  i32.const 4
                  i32.add
                  local.set $q
                  i32.const 0
                  local.set $j
                  block $names
                    loop $name
                      local.get $j
                      local.get $cnt
                      i32.ge_u
                      br_if $names
                      local.get $q
                      local.get $end
                      call $__cgrf_skip_name
                      local.tee $q
                      i32.eqz
                      br_if $bad
                      local.get $j
                      i32.const 1
                      i32.add
                      local.set $j
                      br $name
                    end
                  end
                else
                  local.get $k
                  i32.const 0x08
                  i32.ne
                  br_if $bad
                  ;; variant: [type name][case name][tag:u32][count][children]
                  local.get $q
                  local.get $end
                  call $__cgrf_skip_name
                  local.tee $q
                  i32.eqz
                  br_if $bad
                  local.get $q
                  local.get $end
                  call $__cgrf_skip_name
                  local.tee $q
                  i32.eqz
                  br_if $bad
                  local.get $end
                  local.get $q
                  i32.sub
                  i32.const 8
                  i32.lt_u
                  br_if $bad
                  local.get $q
                  i32.load offset=4
                  local.set $cnt
                  local.get $q
                  i32.const 8
                  i32.add
                  local.set $q
                end
              end
            end
          end
        end
        ;; the children fill the rest exactly, and each is a valid value
        local.get $cnt
        local.get $end
        local.get $q
        i32.sub
        i32.const 2
        i32.shr_u
        i32.gt_u
        br_if $bad
        local.get $cnt
        i32.const 2
        i32.shl
        local.get $end
        local.get $q
        i32.sub
        i32.ne
        br_if $bad
        i32.const 0
        local.set $j
        block $kids
          loop $kid
            local.get $j
            local.get $cnt
            i32.ge_u
            br_if $kids
            local.get $q
            local.get $j
            i32.const 2
            i32.shl
            i32.add
            i32.load
            local.get $depth
            i32.const 1
            i32.add
            call $__cgrf_v.any
            i32.eqz
            br_if $bad
            local.get $j
            i32.const 1
            i32.add
            local.set $j
            br $kid
          end
        end
      end
      i32.const 1
      return
    end
    i32.const 0
  )
  ;; Checked reads for the decoders: an address outside the input sets
  ;; $__cgrf_bad and reads nothing.
  (func $__cgrf_in_range (param $a i32) (param $n i32) (result i32)
    local.get $a
    global.get $__cgrf_in
    i32.ge_u
    local.get $n
    global.get $__cgrf_len
    i32.le_u
    i32.and
    if (result i32)
      local.get $a
      global.get $__cgrf_in
      i32.sub
      global.get $__cgrf_len
      local.get $n
      i32.sub
      i32.le_u
    else
      i32.const 0
    end
    i32.eqz
    if
      i32.const 1
      global.set $__cgrf_bad
      i32.const 0
      return
    end
    i32.const 1
  )
{helpers}  (func $__cgrf_rd.memory.copy (param $dst i32) (param $src i32) (param $n i32)
    local.get $src
    local.get $n
    call $__cgrf_in_range
    if
      local.get $dst
      local.get $src
      local.get $n
      memory.copy
    end
  )
  (func $__granite_bad_host_value unreachable)
  ;; The address past a length-prefixed UTF-8 name at q inside the payload, or 0.
  (func $__cgrf_skip_name (param $q i32) (param $end i32) (result i32)
    (local $n i32)
    local.get $end
    local.get $q
    i32.sub
    i32.const 4
    i32.lt_u
    if
      i32.const 0
      return
    end
    local.get $q
    i32.load
    local.set $n
    local.get $q
    i32.const 4
    i32.add
    local.set $q
    local.get $n
    local.get $end
    local.get $q
    i32.sub
    i32.gt_u
    if
      i32.const 0
      return
    end
    local.get $q
    local.get $n
    call $__cgrf_utf8
    i32.eqz
    if
      i32.const 0
      return
    end
    local.get $q
    local.get $n
    i32.add
  )
"#
    ));
}
