//! The CGRF codec of variants: one encoder and one decoder function per variant.
//!
//! The codec of every other type is generated in line (codegen.rs), unrolled
//! over the type. A variant may contain itself, so it can't be: its codec is a
//! function, and a payload that holds a variant calls that variant's. Each
//! function has its own locals, so a caller has nothing to save around a call.
//!
//! - `$__cgrf_enc.<variant>(value)` writes the value's nodes. The encoder's
//!   state (buffer, cursor, next node index, root index) goes in and comes back
//!   in the `$__cgrf_enc_*` globals.
//! - `$__cgrf_dec.<variant>(in_ptr, node offset)` gives the decoded value.
//!
//! A variant node's payload is `[name_len][name][case_len][case][tag:u32]
//! [count:u32][count child indices]`, one child per payload value. In memory it
//! is `[tag:i32][payloads, contiguous]`.
//!
//! The payloads' own codec keeps locals on the codec stack, 4 KB sized for
//! types that can't recurse. A recursive value can nest any depth, so a
//! function that finds too little room left moves the stack to a heap block
//! while it runs. What bounds the depth is then the validator's MAX_DEPTH on
//! the way in, and the Wasm stack (a trap) on the way out.

use super::cgrf_validate::{CODEC_FRAME, checked_reads, codec_levels, mangle};
use super::codegen::*;
use super::{RecordDef, Type, VariantDef, emit_alloc_const, type_size};
use std::collections::{BTreeMap, HashMap, HashSet};

const KIND_VARIANT: u8 = 0x08;

/// The end of the static codec stack (0xB000-0xBFFF).
const CODEC_STACK_END: usize = 0xC000;
/// The size of a heap block the codec stack moves to.
const CODEC_CHUNK: usize = 4096;

/// The encoder's state, as (wrapper local, global).
const ENC_STATE: [(&str, &str); 3] = [
    ("$out_ptr", "$__cgrf_enc_out"),
    ("$buf_cursor", "$__cgrf_enc_cursor"),
    ("$node_idx", "$__cgrf_enc_nodes"),
];
const ENC_ROOT: &str = "$__cgrf_enc_root";

/// Collects the variants the boundary codecs need, by name.
pub(crate) struct VariantCodecs<'a> {
    records: &'a HashMap<String, RecordDef>,
    variants: &'a HashMap<String, VariantDef>,
    encoded: BTreeMap<String, &'a VariantDef>,
    decoded: BTreeMap<String, &'a VariantDef>,
}

impl<'a> VariantCodecs<'a> {
    pub(crate) fn new(
        records: &'a HashMap<String, RecordDef>,
        variants: &'a HashMap<String, VariantDef>,
    ) -> Self {
        Self {
            records,
            variants,
            encoded: BTreeMap::new(),
            decoded: BTreeMap::new(),
        }
    }

    /// A value of `ty` is encoded: so is every variant it can hold.
    pub(crate) fn add_encoded(&mut self, ty: &Type) {
        let mut seen = HashSet::new();
        collect(
            ty,
            self.records,
            self.variants,
            &mut seen,
            &mut self.encoded,
        );
    }

    /// A value of `ty` is decoded: so is every variant it can hold.
    pub(crate) fn add_decoded(&mut self, ty: &Type) {
        let mut seen = HashSet::new();
        collect(
            ty,
            self.records,
            self.variants,
            &mut seen,
            &mut self.decoded,
        );
    }

    pub(crate) fn emit(&self, out: &mut String) {
        if self.encoded.is_empty() && self.decoded.is_empty() {
            return;
        }
        out.push_str("  ;; ---- the CGRF codec of variants (cgrf_variant.rs) ----\n");
        out.push_str(&format!(
            "  (global $__codec_end (mut i32) (i32.const {CODEC_STACK_END}))\n"
        ));
        if !self.encoded.is_empty() {
            for global in ENC_STATE.iter().map(|(_, g)| *g).chain([ENC_ROOT]) {
                out.push_str(&format!("  (global {global} (mut i32) (i32.const 0))\n"));
            }
        }
        for def in self.encoded.values() {
            emit_encoder(out, def, self.stack_need(def));
        }
        for def in self.decoded.values() {
            let mut code = String::new();
            emit_decoder(&mut code, def, self.stack_need(def));
            // every read of the input checked, as in the wrappers
            out.push_str(&checked_reads(&code));
        }
    }

    /// The most codec stack the variant's payloads use before the next variant's
    /// function checks again.
    fn stack_need(&self, def: &VariantDef) -> usize {
        let payloads = def.cases.iter().flat_map(|c| &c.payload);
        let levels = payloads
            .map(|t| codec_levels(t, self.records, self.variants).expect("a checked type"))
            .max()
            .unwrap_or(0);
        let need = levels * CODEC_FRAME;
        assert!(need <= CODEC_CHUNK);
        need
    }
}

fn collect<'a>(
    ty: &Type,
    records: &HashMap<String, RecordDef>,
    variants: &'a HashMap<String, VariantDef>,
    seen_records: &mut HashSet<String>,
    found: &mut BTreeMap<String, &'a VariantDef>,
) {
    let mut each = |ts: &[Type]| {
        for t in ts {
            collect(t, records, variants, seen_records, found);
        }
    };
    match ty {
        Type::List(t) | Type::Option(t) | Type::Borrow(t) => each(std::slice::from_ref(t)),
        Type::Result(t, e) => {
            each(std::slice::from_ref(t));
            each(std::slice::from_ref(e));
        }
        Type::Tuple(ts) => each(ts),
        Type::Record(name) => {
            if seen_records.insert(name.clone())
                && let Some(def) = records.get(name)
            {
                for f in &def.fields {
                    collect(&f.ty, records, variants, seen_records, found);
                }
            }
        }
        Type::Variant(name) => {
            let def = variants
                .get(name)
                .unwrap_or_else(|| panic!("unknown variant '{name}'"));
            if found.insert(name.clone(), def).is_none() {
                for case in &def.cases {
                    for t in &case.payload {
                        collect(t, records, variants, seen_records, found);
                    }
                }
            }
        }
        _ => {}
    }
}

fn function_name(kind: &str, variant: &str) -> String {
    format!(
        "$__cgrf_{kind}.{}",
        mangle(&Type::Variant(variant.to_string()))
    )
}

/// Encode the variant at `value_local`, leaving its node's index in `$enc_root_idx`.
pub(crate) fn emit_encode_call(out: &mut String, variant: &str, value_local: &str) {
    out.push_str(&format!("    ;; encode variant {variant}\n"));
    for (local, global) in ENC_STATE {
        out.push_str(&format!("    local.get {local}\n    global.set {global}\n"));
    }
    out.push_str(&format!(
        "    local.get {value_local}\n    call {}\n",
        function_name("enc", variant)
    ));
    for (local, global) in ENC_STATE {
        out.push_str(&format!("    global.get {global}\n    local.set {local}\n"));
    }
    out.push_str(&format!(
        "    global.get {ENC_ROOT}\n    local.set $enc_root_idx\n"
    ));
}

/// Decode the variant node at `$dec_node_offset` into `$dec_result`.
pub(crate) fn emit_decode_call(out: &mut String, variant: &str) {
    out.push_str(&format!(
        "    ;; decode variant {variant}\n    local.get $in_ptr\n    local.get $dec_node_offset\n    call {}\n    local.set $dec_result\n",
        function_name("dec", variant)
    ));
}

const STACK_LOCALS: &str = "    (local $var_sp i32)\n    (local $var_stack_end i32)\n    (local $var_chunk i32)\n    (local $var_tag i32)\n";

/// Make sure of `need` bytes of codec stack, on a heap block if this one is short.
fn emit_stack_enter(out: &mut String, need: usize) {
    out.push_str(&format!(
        "    global.get $enc_tuple_sp
    local.set $var_sp
    global.get $__codec_end
    local.set $var_stack_end
    local.get $var_stack_end
    local.get $var_sp
    i32.sub
    i32.const {need}
    i32.lt_u
    if
      i32.const {CODEC_CHUNK}
      call $__alloc
      local.set $var_chunk
      local.get $var_chunk
      global.set $enc_tuple_sp
      local.get $var_chunk
      i32.const {CODEC_CHUNK}
      i32.add
      global.set $__codec_end
    end
"
    ));
}

/// Put the codec stack back ($__free ignores 0).
fn emit_stack_leave(out: &mut String) {
    out.push_str(
        "    local.get $var_sp
    global.set $enc_tuple_sp
    local.get $var_stack_end
    global.set $__codec_end
    local.get $var_chunk
    call $__free
",
    );
}

fn emit_encoder(out: &mut String, def: &VariantDef, need: usize) {
    out.push_str(&format!(
        "  (func {} (param $var_ptr i32)\n    (local $out_ptr i32)\n",
        function_name("enc", &def.name)
    ));
    out.push_str(STACK_LOCALS);
    out.push_str(
        "    (local $var_header i32)\n    (local $var_children i32)\n    (local $var_root i32)\n",
    );
    emit_encoder_locals(out);
    generate_cgrf_array_locals(out);
    for (local, global) in ENC_STATE {
        out.push_str(&format!("    global.get {global}\n    local.set {local}\n"));
    }
    emit_stack_enter(out, need);
    // The node before its children, as a record's.
    out.push_str(
        "    local.get $node_idx
    local.set $var_root
    local.get $node_idx
    i32.const 1
    i32.add
    local.set $node_idx
",
    );
    generate_write_node_header(out, KIND_VARIANT);
    out.push_str("    local.get $enc_header_start\n    local.set $var_header\n");
    out.push_str("    local.get $var_ptr\n    i32.load\n    local.set $var_tag\n");
    out.push_str("    block $var_done\n");
    for (tag, case) in def.cases.iter().enumerate() {
        out.push_str(&format!(
            "    ;; case {}\n    local.get $var_tag\n    i32.const {tag}\n    i32.eq\n    if\n",
            case.name
        ));
        let n = case.payload.len();
        let mut prefix = Vec::new();
        for name in [&def.name, &case.name] {
            prefix.extend((name.len() as u32).to_le_bytes());
            prefix.extend(name.bytes());
        }
        prefix.extend((tag as u32).to_le_bytes());
        prefix.extend((n as u32).to_le_bytes());
        generate_write_bytes_at_cursor(out, &prefix);
        // the child indices, filled in as each payload is encoded
        generate_enc_reserve_const(out, 4 * n);
        out.push_str(&format!(
            "    local.get $buf_cursor\n    local.set $var_children\n    local.get $buf_cursor\n    i32.const {}\n    i32.add\n    local.set $buf_cursor\n",
            4 * n
        ));
        out.push_str(&format!(
            "    local.get $out_ptr\n    local.get $var_header\n    i32.add\n    i32.const {}\n    i32.store offset=4\n",
            prefix.len() + 4 * n
        ));
        let mut offset = 4;
        for (i, ty) in case.payload.iter().enumerate() {
            generate_load_inner_value(out, ty, "$var_ptr", offset);
            generate_cgrf_encode_recursive(out, ty, enc_local_for_type(ty));
            out.push_str(&format!(
                "    local.get $out_ptr\n    local.get $var_children\n    i32.add\n    local.get $enc_root_idx\n    i32.store offset={}\n",
                4 * i
            ));
            offset += type_size(ty);
        }
        out.push_str("    br $var_done\n    end\n");
    }
    out.push_str("    unreachable\n    end\n");
    emit_stack_leave(out);
    for (local, global) in ENC_STATE {
        out.push_str(&format!("    local.get {local}\n    global.set {global}\n"));
    }
    out.push_str(&format!(
        "    local.get $var_root\n    global.set {ENC_ROOT}\n  )\n"
    ));
}

fn emit_decoder(out: &mut String, def: &VariantDef, need: usize) {
    out.push_str(&format!(
        "  (func {} (param $in_ptr i32) (param $node i32) (result i32)\n",
        function_name("dec", &def.name)
    ));
    out.push_str(STACK_LOCALS);
    out.push_str("    (local $var_ptr i32)\n    (local $var_at i32)\n");
    emit_decoder_locals(out);
    generate_cgrf_array_locals(out);
    // An export's input is validated, a host's answer isn't: once a read of it has gone
    // wrong, stop (the wrapper traps), rather than follow what came back in its place.
    out.push_str("    global.get $__cgrf_bad\n    if\n      i32.const 0\n      return\n    end\n");
    emit_stack_enter(out, need);
    // $var_at: the address of the payload, then past its two names
    out.push_str(
        "    local.get $in_ptr\n    local.get $node\n    i32.add\n    i32.const 8\n    i32.add\n    local.set $var_at\n",
    );
    for _ in ["type", "case"] {
        out.push_str(
            "    local.get $var_at\n    local.get $var_at\n    i32.load\n    i32.add\n    i32.const 4\n    i32.add\n    local.set $var_at\n",
        );
    }
    out.push_str("    local.get $var_at\n    i32.load\n    local.set $var_tag\n");
    emit_alloc_const(out, "    ", def.size());
    out.push_str("    local.set $var_ptr\n    local.get $var_ptr\n    local.get $var_tag\n    i32.store\n    block $var_done\n");
    for (tag, case) in def.cases.iter().enumerate() {
        out.push_str(&format!(
            "    ;; case {}\n    local.get $var_tag\n    i32.const {tag}\n    i32.eq\n    if\n",
            case.name
        ));
        let mut offset = 4;
        for (i, ty) in case.payload.iter().enumerate() {
            // past the tag and the count
            out.push_str(&format!(
                "    local.get $var_at\n    i32.load offset={}\n    local.set $dec_child_idx\n",
                8 + 4 * i
            ));
            generate_dec_find_node_by_index(out);
            if !wide_scalar(ty) {
                generate_cgrf_decode_recursive(out, ty);
            }
            emit_store_payload(out, ty, "$var_ptr", offset);
            offset += type_size(ty);
        }
        out.push_str("    br $var_done\n    end\n");
    }
    out.push_str(
        "    ;; a tag no case has\n    i32.const 1\n    global.set $__cgrf_bad\n    end\n",
    );
    emit_stack_leave(out);
    out.push_str("    local.get $var_ptr\n  )\n");
}
