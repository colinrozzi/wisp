use super::*;

// Code generation: typed AST -> WAT for a Pack package, the Pact interface view,
// and the CGRF/Pack encode+decode glue. Downstream of parse/lower/type-check. The
// heap runtime is heap.rs; reference counting is rc.rs.

/// Trap unless local `index` is an index of the list or string in local `object`: both
/// start with their length. Unsigned, so a negative index is out of range too.
fn emit_index_check(out: &mut String, pad: &str, index: u32, object: u32) {
    out.push_str(&format!(
        "{pad}local.get {index}\n{pad}local.get {object}\n{pad}i32.load\n{pad}i32.ge_u\n{pad}if\n{pad}  call $__granite_index_out_of_bounds\n{pad}end\n"
    ));
}

thread_local! {
    /// What each contract failure says, for `emit_failure_functions`.
    static FAILURES: RefCell<Vec<String>> = const { RefCell::new(Vec::new()) };
}

/// The function that traps with `message` as its name. A trap carries no words of its own,
/// but its backtrace names the function it was in, whatever runs the module.
fn failure_function(message: &str) -> String {
    FAILURES.with_borrow_mut(|all| {
        let known = all.iter().position(|m| m == message);
        let i = known.unwrap_or_else(|| {
            all.push(message.to_string());
            all.len() - 1
        });
        format!("$__contract_failed_{i}")
    })
}

fn emit_failure_functions(out: &mut String) {
    for (i, message) in FAILURES.take().iter().enumerate() {
        let mut name = String::new();
        for c in message.chars() {
            match c {
                '"' | '\\' => name.extend(['\\', c]),
                c if c.is_control() => name.push_str(&format!("\\u{{{:x}}}", c as u32)),
                c => name.push(c),
            }
        }
        out.push_str(&format!(
            "  (func $__contract_failed_{i} (@name \"{name}\") unreachable)\n"
        ));
    }
}

/// Emit an expression whose value is stored: in a local, a field, an argument. A unit
/// expression leaves nothing on the stack, but its slot is an i32 like any tuple's, so it
/// gets a 0, which nothing reads through. A load of a unit is undone by `emit_unit_drop`.
#[allow(clippy::too_many_arguments)]
fn gen_slot(
    expr: &Expr,
    out: &mut String,
    indent: usize,
    env: &mut CodegenEnv,
    signatures: &HashMap<String, Signature>,
    globals: &HashMap<String, (Type, bool)>,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
) -> Type {
    let ty = gen_expr(
        expr, out, indent, env, signatures, globals, records, variants, false,
    );
    if is_unit_type(&ty) {
        out.push_str(&format!("{}i32.const 0\n", " ".repeat(indent)));
    }
    ty
}

/// Take back the slot just loaded if it is a unit's, which leaves nothing on the stack.
fn emit_unit_drop(out: &mut String, pad: &str, ty: &Type) {
    if is_unit_type(ty) {
        out.push_str(&format!("{pad}drop\n"));
    }
}

// Expression emission threads distinct lexical and type environments recursively.
#[allow(clippy::too_many_arguments)]
pub(crate) fn gen_expr(
    expr: &Expr,
    out: &mut String,
    indent: usize,
    env: &mut CodegenEnv,
    signatures: &HashMap<String, Signature>,
    globals: &HashMap<String, (Type, bool)>,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
    is_tail: bool, // True if this expression is in tail position
) -> Type {
    let pad = " ".repeat(indent);
    // The node itself, for arms whose fields shadow `expr`.
    let expr_node = expr;
    match expr {
        Expr::Contract { .. } => contract_only(),
        Expr::Internal { op, args } => {
            let arg = args.first().map(|e| {
                gen_expr(
                    e, out, indent, env, signatures, globals, records, variants, false,
                )
            });
            let ty = op
                .result_type(arg.clone())
                .expect("the compiler wrote a well-typed operation");
            match op {
                Internal::Fail(message) => out.push_str(&format!(
                    "{pad}call {}\n{pad}unreachable\n",
                    failure_function(message)
                )),
                Internal::TupleField(i) => {
                    let Some(Type::Tuple(fields)) = &arg else {
                        unreachable!("result_type wants a tuple")
                    };
                    let offset: usize = fields[..*i].iter().map(type_size).sum();
                    let load = match &ty {
                        Type::S64 | Type::U64 => "i64.load",
                        Type::F32 => "f32.load",
                        Type::F64 => "f64.load",
                        _ => "i32.load",
                    };
                    let tuple = env.declare_local(Type::S32);
                    out.push_str(&format!(
                        "{pad}local.tee {tuple}\n{pad}{load} offset={offset}\n"
                    ));
                    if rc_on() {
                        if is_counted(&ty) {
                            emit_dup(out, &pad);
                        }
                        emit_drop_local(out, &pad, tuple, &Type::Tuple(fields.clone()));
                    }
                }
                Internal::Retype(_) | Internal::Unit => {}
            }
            ty
        }
        Expr::At { .. } => unreachable!("strip_locations ran before codegen"),
        Expr::Int { value, ty } => {
            let instr = match ty {
                // i32-backed scalars (Bool/U8/U16/U32 live in an i32 in Wisp memory).
                Type::S32 | Type::Bool | Type::U8 | Type::U16 | Type::U32 => "i32.const",
                Type::S64 | Type::U64 => "i64.const",
                _ => panic!("integer literal not supported for {:?}", ty),
            };
            out.push_str(&format!("{}{} {}\n", pad, instr, *value));
            ty.clone()
        }
        Expr::Float { value, ty } => {
            match ty {
                Type::F32 => out.push_str(&format!("{}f32.const {}\n", pad, *value as f32)),
                Type::F64 => out.push_str(&format!("{}f64.const {}\n", pad, *value)),
                _ => panic!("float literal not supported for {:?}", ty),
            }
            ty.clone()
        }
        Expr::StringLiteral(s) => {
            // The literal lives once in static data; evaluate to its address.
            out.push_str(&format!("{}i32.const {}\n", pad, intern_static_string(s)));
            Type::Str
        }
        Expr::Ascribe { expr, ty } => {
            let from_ty = gen_expr(
                expr, out, indent, env, signatures, globals, records, variants, false,
            );
            if from_ty == *ty {
                return from_ty;
            }
            let instrs = conversion_instr(&from_ty, ty)
                .unwrap_or_else(|| panic!("unsupported conversion {:?} -> {:?}", from_ty, ty));
            for instr in instrs {
                out.push_str(&format!("{}{}\n", pad, instr));
            }
            ty.clone()
        }
        Expr::Var(name) => {
            let (idx, ty) = env.lookup(name);
            out.push_str(&format!("{}local.get {}\n", pad, idx));
            let borrowed = rc_take_borrow(expr);
            // A borrowed parameter is never moved: each use that needs a
            // reference takes one.
            let moved = rc_is_last(expr) && !env.is_borrowed(name);
            if rc_on() && is_counted(&ty) && !moved && !borrowed {
                emit_dup(out, &pad);
            }
            emit_unit_drop(out, &pad, &ty);
            ty
        }
        Expr::Call { name, args } => {
            let sig = signatures
                .get(name)
                .unwrap_or_else(|| panic!("Missing signature for {}", name));
            // RC: an argument for a borrowed parameter is read without a count
            // when it can be (rc_borrow_read); otherwise the caller holds it for
            // the call and drops it after, which rules out a tail call.
            let mut after_call: Vec<(u32, Type)> = Vec::new();
            for (i, arg) in args.iter().enumerate() {
                let to_borrowed = rc_on() && rc_param_borrowed(name, i);
                let later: Vec<&Expr> = args[i + 1..].iter().collect();
                let read =
                    to_borrowed && rc_borrow_arg(arg, &later, Some(name), &|n| env.is_borrowed(n));
                let ty = gen_slot(
                    arg, out, indent, env, signatures, globals, records, variants,
                );
                if to_borrowed && !read && is_counted(&ty) {
                    let l = env.declare_local(Type::S32);
                    out.push_str(&format!("{}local.tee {}\n", pad, l));
                    after_call.push((l, ty));
                }
            }
            // Use return_call for tail position to enable tail call optimization
            if is_tail && after_call.is_empty() {
                out.push_str(&format!("{}return_call ${}\n", pad, name));
            } else {
                out.push_str(&format!("{}call ${}\n", pad, name));
                for (l, ty) in &after_call {
                    emit_drop_local(out, &pad, *l, ty);
                }
            }
            sig.result.clone()
        }
        Expr::If {
            cond,
            then_branch,
            else_branch,
        } => {
            let cond_ty = gen_expr(
                cond, out, indent, env, signatures, globals, records, variants, false,
            );
            if !matches!(cond_ty, Type::S32 | Type::Bool) {
                panic!("if condition must be s32 or bool");
            }
            let result_ty = expr_type(then_branch, env, signatures, globals, records, variants);
            let branch_drops = rc_branch_drops(&[then_branch, else_branch]);
            out.push_str(&format!("{}(if {}\n", pad, emit_wat_result(&result_ty)));
            out.push_str(&format!("{}  (then\n", pad));
            emit_drop_names(out, &format!("{pad}    "), env, &branch_drops[0]);
            gen_expr(
                then_branch,
                out,
                indent + 4,
                env,
                signatures,
                globals,
                records,
                variants,
                is_tail, // Both branches inherit tail position
            );
            out.push_str(&format!("{}  )\n", pad));
            out.push_str(&format!("{}  (else\n", pad));
            emit_drop_names(out, &format!("{pad}    "), env, &branch_drops[1]);
            let else_ty = gen_expr(
                else_branch,
                out,
                indent + 4,
                env,
                signatures,
                globals,
                records,
                variants,
                is_tail, // Both branches inherit tail position
            );
            if else_ty != result_ty {
                panic!(
                    "if branches must match types: {:?} vs {:?}",
                    result_ty, else_ty
                );
            }
            out.push_str(&format!("{}  )\n", pad));
            out.push_str(&format!("{})\n", pad));
            result_ty
        }
        Expr::Let {
            name, value, body, ..
        } => {
            // RC: a string-addr/any-addr here keeps its object alive to the end of
            // the body (§3.6), so the body cannot end in a tail call.
            let keeps_alive = rc_on() && (has_direct_addr(value) || has_direct_addr(body));
            if keeps_alive {
                rc_push_addr_frame();
            }
            // RC: a field or element of something that outlives the body binds a
            // borrowed reference: no dup now, no drop later (rc_borrowed_let).
            let borrow_let = rc_borrowed_let(value, body, &|n| env.is_borrowed(n));
            let value_ty = gen_slot(
                value, out, indent, env, signatures, globals, records, variants,
            );
            let idx = env.declare_local(value_ty.clone());
            out.push_str(&format!("{}local.set {}\n", pad, idx));
            env.push_binding(name.clone(), idx);
            if borrow_let {
                env.mark_borrowed(idx);
            } else if rc_on() && is_counted(&value_ty) && !rc_live_in(body).contains(name) {
                emit_drop_local(out, &pad, idx, &value_ty);
            }
            let body_ty = gen_expr(
                body,
                out,
                indent,
                env,
                signatures,
                globals,
                records,
                variants,
                is_tail && !keeps_alive,
            );
            env.pop_binding();
            if keeps_alive {
                rc_pop_addr_frame(out, &pad);
            }
            body_ty
        }
        Expr::Begin { exprs } => {
            let mut last_ty = Type::S32;
            for (i, expr) in exprs.iter().enumerate() {
                let is_last = i == exprs.len() - 1;
                last_ty = gen_expr(
                    expr,
                    out,
                    indent,
                    env,
                    signatures,
                    globals,
                    records,
                    variants,
                    is_last && is_tail,
                );
                if !is_last && !is_unit_type(&last_ty) {
                    // Drop the value of non-final expressions (only if they return a value)
                    if rc_on() && is_counted(&last_ty) {
                        emit_drop(out, &pad, &last_ty);
                    } else {
                        out.push_str(&format!("{}drop\n", pad));
                    }
                }
            }
            last_ty
        }
        Expr::WasmInstr { name, args } => {
            let instr_info = lookup_wasm_instr(name)
                .unwrap_or_else(|| panic!("Missing WASM instruction info for {}", name));

            // Special handling for const instructions - they take immediates, not stack values
            if name.ends_with(".const") {
                if args.len() != 1 {
                    panic!("{} expects exactly 1 argument", name);
                }
                match &args[0] {
                    Expr::Int { value, .. } => {
                        out.push_str(&format!("{}{} {}\n", pad, name, value));
                    }
                    Expr::Float { value, .. } => {
                        out.push_str(&format!("{}{} {}\n", pad, name, value));
                    }
                    _ => panic!("{} requires a literal value", name),
                }
            } else if name.ends_with(".store")
                || name == "i32.store8"
                || name == "i32.store16"
                || name == "i64.store8"
                || name == "i64.store16"
                || name == "i64.store32"
            {
                // Store instructions: emit address, then value, then store
                // Note: In WASM stores don't return values, but we make them return the stored value
                // We save the value in a local, emit the store, then restore it
                if args.len() != 2 {
                    panic!("{} expects exactly 2 arguments (address, value)", name);
                }

                // Emit and save the value first
                let value_ty = gen_expr(
                    &args[1], out, indent, env, signatures, globals, records, variants, false,
                );
                let value_local = env.declare_local(value_ty);
                out.push_str(&format!("{}local.set {}\n", pad, value_local));

                // Emit the address
                gen_expr(
                    &args[0], out, indent, env, signatures, globals, records, variants, false,
                );

                // Get the value back
                out.push_str(&format!("{}local.get {}\n", pad, value_local));

                // Emit the store
                out.push_str(&format!("{}{}\n", pad, name));

                // Put the value back on the stack as the "return value"
                out.push_str(&format!("{}local.get {}\n", pad, value_local));
            } else {
                // Normal instructions - emit args then instruction
                let arg_tys: Vec<Type> = args
                    .iter()
                    .map(|arg| {
                        gen_expr(
                            arg, out, indent, env, signatures, globals, records, variants, false,
                        )
                    })
                    .collect();
                out.push_str(&format!("{}{}\n", pad, name));
                if let Some(info) = lookup_wasm_instr_for(name, &arg_tys) {
                    return info.result;
                }
            }
            instr_info.result
        }
        Expr::GlobalGet { name } => {
            out.push_str(&format!("{}global.get {}\n", pad, name));
            let (ty, _) = globals.get(name).expect("global should exist");
            if rc_on() && rc_take_global(expr_node) {
                // Moved out: the global holds 0 until its global.set stores back.
                out.push_str(&format!("{pad}i32.const 0\n{pad}global.set {name}\n"));
            } else if rc_on() && is_counted(ty) && !rc_take_borrow(expr_node) {
                emit_dup(out, &pad);
            }
            emit_unit_drop(out, &pad, ty);
            ty.clone()
        }
        Expr::GlobalSet { name, value } => {
            // Global.set consumes the value, so we save it to a local first
            // and restore it after to return the value for composability
            rc_mark_take(name, value);
            let value_ty = gen_slot(
                value, out, indent, env, signatures, globals, records, variants,
            );
            let value_local = env.declare_local(value_ty.clone());
            out.push_str(&format!("{}local.set {}\n", pad, value_local));
            // RC: the global owns its value; drop the old one after the store (the
            // new value may be built from it), and return a second reference.
            let counted = rc_on() && is_counted(&value_ty);
            if counted {
                out.push_str(&format!("{}global.get {}\n", pad, name));
            }
            out.push_str(&format!("{}local.get {}\n", pad, value_local));
            out.push_str(&format!("{}global.set {}\n", pad, name));
            if counted {
                emit_drop(out, &pad, &value_ty);
            }
            out.push_str(&format!("{}local.get {}\n", pad, value_local));
            if counted {
                emit_dup(out, &pad);
            }
            emit_unit_drop(out, &pad, &value_ty);
            value_ty
        }
        Expr::RecordConstruct {
            record_name,
            fields,
        } => {
            let record_def = records.get(record_name).expect("record should exist");
            let size = record_def.size();

            // Allocate the record
            // Save the base pointer to a local
            let ptr_local = env.declare_local(Type::S32);

            // ptr = alloc(size)
            emit_alloc_const(out, &pad, size);
            out.push_str(&format!("{}local.set {}\n", pad, ptr_local));

            // Store each field at the appropriate offset
            for (i, (field_expr, field_def)) in
                fields.iter().zip(record_def.fields.iter()).enumerate()
            {
                let offset = record_def.field_offset(i);

                // Compute address: ptr + offset
                out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
                if offset > 0 {
                    out.push_str(&format!("{}i32.const {}\n", pad, offset));
                    out.push_str(&format!("{}i32.add\n", pad));
                }

                // Evaluate the field expression
                gen_slot(
                    field_expr, out, indent, env, signatures, globals, records, variants,
                );

                // Store based on field type
                let store_instr = match &field_def.ty {
                    Type::Int => contract_only(),
                    Type::S32 => "i32.store",
                    Type::S64 => "i64.store",
                    Type::U64 => "i64.store",
                    Type::Bool => "i32.store",
                    Type::U16 | Type::U32 => "i32.store",
                    Type::F32 => "f32.store",
                    Type::F64 => "f64.store",
                    // All compound types are pointers, resources are i32 handles
                    Type::Record(_)
                    | Type::Variant(_)
                    | Type::Option(_)
                    | Type::Result(_, _)
                    | Type::List(_)
                    | Type::Str
                    | Type::Tuple(_)
                    | Type::U8
                    | Type::Resource(_)
                    | Type::Borrow(_)
                    | Type::Any => "i32.store",
                };
                out.push_str(&format!("{}{}\n", pad, store_instr));
            }

            // Return the pointer to the record
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            Type::Record(record_name.clone())
        }
        Expr::RecordAccess {
            record_name,
            field_name,
            expr,
        } => {
            let record_def = records.get(record_name).expect("record should exist");

            // Find the field and its offset
            let (field_idx, field_def) = record_def
                .fields
                .iter()
                .enumerate()
                .find(|(_, f)| f.name == *field_name)
                .expect("field should exist");
            let offset = record_def.field_offset(field_idx);

            // Evaluate the record expression (gives us the pointer). A borrowed
            // field read borrows its record too (rc_borrow_read checked it can).
            let field_borrowed = rc_take_borrow(expr_node);
            let borrowed = rc_borrow_read(expr, &[], &|n| env.is_borrowed(n));
            gen_expr(
                expr, out, indent, env, signatures, globals, records, variants, false,
            );
            let rec_local = (rc_on() && !borrowed).then(|| {
                let l = env.declare_local(Type::S32);
                out.push_str(&format!("{}local.tee {}\n", pad, l));
                l
            });

            // Add offset if non-zero
            if offset > 0 {
                out.push_str(&format!("{}i32.const {}\n", pad, offset));
                out.push_str(&format!("{}i32.add\n", pad));
            }

            // Load based on field type
            let load_instr = match &field_def.ty {
                Type::Int => contract_only(),
                Type::S32 => "i32.load",
                Type::S64 => "i64.load",
                Type::U64 => "i64.load",
                Type::Bool => "i32.load",
                Type::U16 | Type::U32 => "i32.load",
                Type::F32 => "f32.load",
                Type::F64 => "f64.load",
                // All compound types are pointers, resources are i32 handles
                Type::Record(_)
                | Type::Variant(_)
                | Type::Option(_)
                | Type::Result(_, _)
                | Type::List(_)
                | Type::Str
                | Type::Tuple(_)
                | Type::U8
                | Type::Resource(_)
                | Type::Borrow(_)
                | Type::Any => "i32.load",
            };
            out.push_str(&format!("{}{}\n", pad, load_instr));
            if rc_on() && is_counted(&field_def.ty) && !field_borrowed {
                emit_dup(out, &pad);
            }
            if let Some(l) = rec_local {
                emit_drop_local(out, &pad, l, &Type::Record(record_name.clone()));
            }
            emit_unit_drop(out, &pad, &field_def.ty);
            field_def.ty.clone()
        }
        Expr::VariantConstruct {
            variant_name,
            case_name,
            payload,
        } => {
            let variant_def = variants.get(variant_name).expect("variant should exist");
            let (case_idx, case) = variant_def.find_case(case_name).expect("case should exist");
            let size = variant_def.size();

            // Allocate the variant
            let ptr_local = env.declare_local(Type::S32);

            // ptr = alloc(size), or the matched block this arm may reuse (§3.4)
            if let Some(tok) = rc_take_reuse(expr_node) {
                out.push_str(&format!("{pad}local.get {tok}\n{pad}if (result i32)\n{pad}  local.get {tok}\n{pad}else\n"));
                emit_alloc_const(out, &format!("{pad}  "), size);
                out.push_str(&format!("{pad}end\n"));
            } else {
                emit_alloc_const(out, &pad, size);
            }
            out.push_str(&format!("{}local.set {}\n", pad, ptr_local));

            // Store discriminant (case index) at offset 0
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const {}\n", pad, case_idx));
            out.push_str(&format!("{}i32.store\n", pad));

            // Store payload values starting at offset 4 (after discriminant)
            let mut payload_offset = 4;
            for (payload_expr, payload_ty) in payload.iter().zip(case.payload.iter()) {
                // Compute address: ptr + payload_offset
                out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
                out.push_str(&format!("{}i32.const {}\n", pad, payload_offset));
                out.push_str(&format!("{}i32.add\n", pad));

                // Evaluate the payload expression
                gen_slot(
                    payload_expr,
                    out,
                    indent,
                    env,
                    signatures,
                    globals,
                    records,
                    variants,
                );

                // Store based on payload type
                let store_instr = match payload_ty {
                    Type::Int => contract_only(),
                    Type::S32 => "i32.store",
                    Type::S64 => "i64.store",
                    Type::U64 => "i64.store",
                    Type::Bool => "i32.store",
                    Type::U16 | Type::U32 => "i32.store",
                    Type::F32 => "f32.store",
                    Type::F64 => "f64.store",
                    Type::Record(_)
                    | Type::Variant(_)
                    | Type::Option(_)
                    | Type::Result(_, _)
                    | Type::List(_)
                    | Type::Str
                    | Type::Tuple(_)
                    | Type::U8
                    | Type::Resource(_)
                    | Type::Borrow(_)
                    | Type::Any => "i32.store",
                };
                out.push_str(&format!("{}{}\n", pad, store_instr));
                payload_offset += type_size(payload_ty);
            }

            // Return the pointer to the variant
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            Type::Variant(variant_name.clone())
        }
        Expr::Match {
            expr: scrutinee,
            cases,
        } => {
            // Keep the checked language type, including pointer-backed values.
            let result_ty = expr_type(expr, env, signatures, globals, records, variants);
            let arm_exprs: Vec<&Expr> = cases.iter().map(|a| &a.body).collect();
            let scrutinee_borrowed = rc_borrow_read(scrutinee, &arm_exprs, &|n| env.is_borrowed(n));
            // RC: the bindings borrow too when the scrutinee outlives every arm.
            let bindings_borrowed =
                scrutinee_borrowed && rc_outlives(scrutinee, &arm_exprs, &|n| env.is_borrowed(n));
            // Evaluate the expression to get the pointer
            let expr_ty = gen_expr(
                scrutinee, out, indent, env, signatures, globals, records, variants, false,
            );

            // Save the pointer to a local
            let value_ptr = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.set {}\n", pad, value_ptr));

            // A `_` wildcard is one arm, last (match_arms, as the checker sees it), emitted
            // once as the dispatch's final else. Every arm is the source's own node, so
            // RC's analysis of the function covers it.
            let nested = matches_nested(cases, &expr_ty);
            let effective = match_arms(cases, &expr_ty, variants);
            let cases = &effective;
            // RC: per arm, the outer bindings that die at its start.
            let arm_bodies: Vec<&Expr> = cases.iter().map(|a| &a.body).collect();
            let arm_drops = rc_branch_drops(&arm_bodies);

            // A pattern inside a pattern, or a record: each arm is a block, left for the
            // next one's as soon as a test fails. Every arm's body is emitted once.
            if nested {
                let done = format!("$matched_{value_ptr}");
                out.push_str(&format!(
                    "{pad}(block {done} {}\n",
                    emit_wat_result(&result_ty)
                ));
                let inner = format!("{pad}    ");
                for (i, arm) in effective.iter().enumerate() {
                    let next = format!("$no_match_{value_ptr}_{i}");
                    out.push_str(&format!("{pad}  (block {next}\n"));
                    let mut found = Vec::new();
                    if !arm.is_wildcard() {
                        let (name, parts) = (&arm.case_name, &arm.parts);
                        let at = (value_ptr, &expr_ty);
                        emit_pattern_test(
                            out, &inner, env, name, parts, at, &next, records, variants, &mut found,
                        );
                    }
                    emit_drop_names(out, &inner, env, &arm_drops[i]);
                    let saved_binding_count = env.bindings.len();
                    for (name, (ptr, offset, ty)) in arm.bindings.iter().zip(found) {
                        emit_field_load(out, &inner, ptr, offset, &ty);
                        if !bindings_borrowed {
                            rc_dup_binding(out, &pad, &ty, &arm.body, name);
                        }
                        let idx = env.declare_local(ty);
                        out.push_str(&format!("{inner}local.set {idx}\n"));
                        env.push_binding(name.clone(), idx);
                        if bindings_borrowed {
                            env.mark_borrowed(idx);
                        }
                    }
                    if rc_on() && !scrutinee_borrowed {
                        emit_drop_local(out, &inner, value_ptr, &expr_ty);
                    }
                    gen_expr(
                        &arm.body,
                        out,
                        indent + 4,
                        env,
                        signatures,
                        globals,
                        records,
                        variants,
                        is_tail,
                    );
                    while env.bindings.len() > saved_binding_count {
                        env.pop_binding();
                    }
                    out.push_str(&format!("{inner}br {done}\n{pad}  )\n"));
                }
                // The checker found an arm for every value.
                out.push_str(&format!("{pad}  unreachable\n{pad})\n"));
                return result_ty;
            }

            // Handle Option, Result, and Variant types
            match &expr_ty {
                Type::Option(inner_ty) => {
                    // Option: discriminant 0 = none, 1 = some
                    // Load discriminant (none to test when the only arm is a wildcard)
                    if cases.len() > 1 {
                        out.push_str(&format!("{}local.get {}\n", pad, value_ptr));
                        out.push_str(&format!("{}i32.load\n", pad));
                    }

                    let num_cases = cases.len();
                    for (i, arm) in cases.iter().enumerate() {
                        if arm.case_name == "_" {
                            // the wildcard, last: the chain's final else, emitted once. It
                            // binds nothing, so an owned scrutinee is released whole here,
                            // payloads and all, as every named arm releases it.
                            emit_drop_names(out, &format!("{pad}    "), env, &arm_drops[i]);
                            if rc_on() && !scrutinee_borrowed {
                                emit_drop_local(out, &format!("{pad}    "), value_ptr, &expr_ty);
                            }
                            gen_expr(
                                &arm.body,
                                out,
                                indent + 4,
                                env,
                                signatures,
                                globals,
                                records,
                                variants,
                                is_tail,
                            );
                            continue;
                        }
                        let case_idx = match arm.case_name.as_str() {
                            "none" => 0,
                            "some" => 1,
                            _ => panic!("invalid option case"),
                        };

                        // Compare discriminant with case index
                        if i > 0 {
                            out.push_str(&format!("{}local.get {}\n", pad, value_ptr));
                            out.push_str(&format!("{}i32.load\n", pad));
                        }
                        out.push_str(&format!("{}i32.const {}\n", pad, case_idx));
                        out.push_str(&format!("{}i32.eq\n", pad));

                        let is_last = i == num_cases - 1;
                        if !is_last || num_cases > 1 {
                            out.push_str(&format!("{}(if {}\n", pad, emit_wat_result(&result_ty)));
                            out.push_str(&format!("{}  (then\n", pad));
                        }

                        // Load payload for 'some' case
                        emit_drop_names(out, &format!("{pad}    "), env, &arm_drops[i]);
                        let saved_binding_count = env.bindings.len();
                        if arm.case_name == "some" && !arm.bindings.is_empty() {
                            out.push_str(&format!("{}    local.get {}\n", pad, value_ptr));
                            out.push_str(&format!("{}    i32.const 4\n", pad));
                            out.push_str(&format!("{}    i32.add\n", pad));

                            let load_instr = match **inner_ty {
                                Type::Int => contract_only(),
                                Type::S32 => "i32.load",
                                Type::S64 => "i64.load",
                                Type::U64 => "i64.load",
                                Type::Bool => "i32.load",
                                Type::U16 | Type::U32 => "i32.load",
                                Type::F32 => "f32.load",
                                Type::F64 => "f64.load",
                                Type::Record(_)
                                | Type::Variant(_)
                                | Type::Option(_)
                                | Type::Result(_, _)
                                | Type::List(_)
                                | Type::Str
                                | Type::Tuple(_)
                                | Type::U8
                                | Type::Resource(_)
                                | Type::Borrow(_)
                                | Type::Any => "i32.load",
                            };
                            out.push_str(&format!("{}    {}\n", pad, load_instr));

                            if !bindings_borrowed {
                                rc_dup_binding(out, &pad, inner_ty, &arm.body, &arm.bindings[0]);
                            }
                            let idx = env.declare_local((**inner_ty).clone());
                            out.push_str(&format!("{}    local.set {}\n", pad, idx));
                            env.push_binding(arm.bindings[0].clone(), idx);
                            if bindings_borrowed {
                                env.mark_borrowed(idx);
                            }
                        }

                        if rc_on() && !scrutinee_borrowed {
                            emit_drop_local(out, &format!("{pad}    "), value_ptr, &expr_ty);
                        }
                        // Generate arm body - inherits tail position
                        gen_expr(
                            &arm.body,
                            out,
                            indent + 4,
                            env,
                            signatures,
                            globals,
                            records,
                            variants,
                            is_tail,
                        );

                        // Pop bindings
                        while env.bindings.len() > saved_binding_count {
                            env.pop_binding();
                        }

                        if !is_last {
                            out.push_str(&format!("{}  )\n", pad));
                            out.push_str(&format!("{}  (else\n", pad));
                        } else if num_cases > 1 {
                            out.push_str(&format!("{}  )\n", pad));
                            out.push_str(&format!("{}  (else\n", pad));
                            out.push_str(&format!("{}    unreachable\n", pad));
                            out.push_str(&format!("{}  )\n", pad));
                            out.push_str(&format!("{})\n", pad));
                        }
                    }

                    // Close all if-else blocks
                    for _ in 0..num_cases.saturating_sub(1) {
                        out.push_str(&format!("{}  )\n", pad));
                        out.push_str(&format!("{})\n", pad));
                    }

                    result_ty
                }
                Type::Result(ok_ty, err_ty) => {
                    // Result: discriminant 0 = ok, 1 = err
                    // Load discriminant (none to test when the only arm is a wildcard)
                    if cases.len() > 1 {
                        out.push_str(&format!("{}local.get {}\n", pad, value_ptr));
                        out.push_str(&format!("{}i32.load\n", pad));
                    }

                    let num_cases = cases.len();
                    for (i, arm) in cases.iter().enumerate() {
                        if arm.case_name == "_" {
                            // the wildcard, last: the chain's final else, emitted once. It
                            // binds nothing, so an owned scrutinee is released whole here,
                            // payloads and all, as every named arm releases it.
                            emit_drop_names(out, &format!("{pad}    "), env, &arm_drops[i]);
                            if rc_on() && !scrutinee_borrowed {
                                emit_drop_local(out, &format!("{pad}    "), value_ptr, &expr_ty);
                            }
                            gen_expr(
                                &arm.body,
                                out,
                                indent + 4,
                                env,
                                signatures,
                                globals,
                                records,
                                variants,
                                is_tail,
                            );
                            continue;
                        }
                        let (case_idx, payload_ty) = match arm.case_name.as_str() {
                            "ok" => (0, (**ok_ty).clone()),
                            "err" => (1, (**err_ty).clone()),
                            _ => panic!("invalid result case"),
                        };

                        // Compare discriminant with case index
                        if i > 0 {
                            out.push_str(&format!("{}local.get {}\n", pad, value_ptr));
                            out.push_str(&format!("{}i32.load\n", pad));
                        }
                        out.push_str(&format!("{}i32.const {}\n", pad, case_idx));
                        out.push_str(&format!("{}i32.eq\n", pad));

                        let is_last = i == num_cases - 1;
                        if !is_last || num_cases > 1 {
                            out.push_str(&format!("{}(if {}\n", pad, emit_wat_result(&result_ty)));
                            out.push_str(&format!("{}  (then\n", pad));
                        }

                        // Load payload
                        emit_drop_names(out, &format!("{pad}    "), env, &arm_drops[i]);
                        let saved_binding_count = env.bindings.len();
                        if !arm.bindings.is_empty() {
                            out.push_str(&format!("{}    local.get {}\n", pad, value_ptr));
                            out.push_str(&format!("{}    i32.const 4\n", pad));
                            out.push_str(&format!("{}    i32.add\n", pad));

                            let load_instr = match payload_ty {
                                Type::Int => contract_only(),
                                Type::S32 => "i32.load",
                                Type::S64 => "i64.load",
                                Type::U64 => "i64.load",
                                Type::Bool => "i32.load",
                                Type::U16 | Type::U32 => "i32.load",
                                Type::F32 => "f32.load",
                                Type::F64 => "f64.load",
                                Type::Record(_)
                                | Type::Variant(_)
                                | Type::Option(_)
                                | Type::Result(_, _)
                                | Type::List(_)
                                | Type::Str
                                | Type::Tuple(_)
                                | Type::U8
                                | Type::Resource(_)
                                | Type::Borrow(_)
                                | Type::Any => "i32.load",
                            };
                            out.push_str(&format!("{}    {}\n", pad, load_instr));

                            if !bindings_borrowed {
                                rc_dup_binding(out, &pad, &payload_ty, &arm.body, &arm.bindings[0]);
                            }
                            let idx = env.declare_local(payload_ty.clone());
                            out.push_str(&format!("{}    local.set {}\n", pad, idx));
                            env.push_binding(arm.bindings[0].clone(), idx);
                            if bindings_borrowed {
                                env.mark_borrowed(idx);
                            }
                        }

                        if rc_on() && !scrutinee_borrowed {
                            emit_drop_local(out, &format!("{pad}    "), value_ptr, &expr_ty);
                        }
                        // Generate arm body - inherits tail position
                        gen_expr(
                            &arm.body,
                            out,
                            indent + 4,
                            env,
                            signatures,
                            globals,
                            records,
                            variants,
                            is_tail,
                        );

                        // Pop bindings
                        while env.bindings.len() > saved_binding_count {
                            env.pop_binding();
                        }

                        if !is_last {
                            out.push_str(&format!("{}  )\n", pad));
                            out.push_str(&format!("{}  (else\n", pad));
                        } else if num_cases > 1 {
                            out.push_str(&format!("{}  )\n", pad));
                            out.push_str(&format!("{}  (else\n", pad));
                            out.push_str(&format!("{}    unreachable\n", pad));
                            out.push_str(&format!("{}  )\n", pad));
                            out.push_str(&format!("{})\n", pad));
                        }
                    }

                    // Close all if-else blocks
                    for _ in 0..num_cases.saturating_sub(1) {
                        out.push_str(&format!("{}  )\n", pad));
                        out.push_str(&format!("{})\n", pad));
                    }

                    result_ty
                }
                Type::Variant(variant_name) => {
                    let variant_def = variants.get(variant_name).expect("variant should exist");

                    // For simplicity, use nested if-else for now
                    let num_cases = cases.len();

                    // A single-case variant always matches, so no discriminant test is
                    // emitted (emitting one would leave the comparison on the stack with
                    // no branch to consume it). Multi-case matches load it to compare.
                    if num_cases > 1 {
                        out.push_str(&format!("{}local.get {}\n", pad, value_ptr));
                        out.push_str(&format!("{}i32.load\n", pad));
                    }

                    for (i, arm) in cases.iter().enumerate() {
                        if arm.case_name == "_" {
                            // the wildcard, last: the chain's final else, emitted once. It
                            // binds nothing, so an owned scrutinee is released whole here,
                            // payloads and all, as every named arm releases it.
                            emit_drop_names(out, &format!("{pad}    "), env, &arm_drops[i]);
                            if rc_on() && !scrutinee_borrowed {
                                emit_drop_local(out, &format!("{pad}    "), value_ptr, &expr_ty);
                            }
                            gen_expr(
                                &arm.body,
                                out,
                                indent + 4,
                                env,
                                signatures,
                                globals,
                                records,
                                variants,
                                is_tail,
                            );
                            continue;
                        }
                        let (case_idx, case) = variant_def
                            .find_case(&arm.case_name)
                            .expect("case should exist");

                        let is_last = i == num_cases - 1;
                        if num_cases > 1 {
                            // Compare discriminant with case index.
                            if i > 0 {
                                out.push_str(&format!("{}local.get {}\n", pad, value_ptr));
                                out.push_str(&format!("{}i32.load\n", pad));
                            }
                            out.push_str(&format!("{}i32.const {}\n", pad, case_idx));
                            out.push_str(&format!("{}i32.eq\n", pad));
                            out.push_str(&format!("{}(if {}\n", pad, emit_wat_result(&result_ty)));
                            out.push_str(&format!("{}  (then\n", pad));
                        }

                        // Load payload values into locals and bind them
                        emit_drop_names(out, &format!("{pad}    "), env, &arm_drops[i]);
                        let saved_binding_count = env.bindings.len();
                        let mut payload_offset = 4;
                        // RC (§3.4): an owned scrutinee is specialized below on its
                        // count, so the bindings load without a dup here.
                        let specialize = rc_on() && !scrutinee_borrowed;
                        let live = rc_live_in(&arm.body);
                        let mut counted_bindings: Vec<(u32, Type, bool)> = Vec::new();
                        for (binding, payload_ty) in arm.bindings.iter().zip(case.payload.iter()) {
                            // Load payload value
                            out.push_str(&format!("{}    local.get {}\n", pad, value_ptr));
                            out.push_str(&format!("{}    i32.const {}\n", pad, payload_offset));
                            out.push_str(&format!("{}    i32.add\n", pad));

                            let load_instr = match payload_ty {
                                Type::Int => contract_only(),
                                Type::S32 => "i32.load",
                                Type::S64 => "i64.load",
                                Type::U64 => "i64.load",
                                Type::Bool => "i32.load",
                                Type::U16 | Type::U32 => "i32.load",
                                Type::F32 => "f32.load",
                                Type::F64 => "f64.load",
                                Type::Record(_)
                                | Type::Variant(_)
                                | Type::Option(_)
                                | Type::Result(_, _)
                                | Type::List(_)
                                | Type::Str
                                | Type::Tuple(_)
                                | Type::U8
                                | Type::Resource(_)
                                | Type::Borrow(_)
                                | Type::Any => "i32.load",
                            };
                            out.push_str(&format!("{}    {}\n", pad, load_instr));

                            if !bindings_borrowed && !specialize {
                                rc_dup_binding(out, &pad, payload_ty, &arm.body, binding);
                            }
                            // Save to local
                            let idx = env.declare_local(payload_ty.clone());
                            out.push_str(&format!("{}    local.set {}\n", pad, idx));
                            env.push_binding(binding.clone(), idx);
                            if bindings_borrowed {
                                env.mark_borrowed(idx);
                            }
                            if specialize && is_counted(payload_ty) {
                                counted_bindings.push((
                                    idx,
                                    payload_ty.clone(),
                                    live.contains(binding),
                                ));
                            }

                            payload_offset += type_size(payload_ty);
                        }

                        if specialize {
                            // Unique: the bindings take the children's references;
                            // drop the unused ones, then the block is free, or the
                            // arm's constructor reuses it. Shared: the bindings take
                            // new references, and the scrutinee loses one.
                            let p4 = format!("{pad}    ");
                            let p6 = format!("{pad}      ");
                            let reuse = matches!(&arm.body, Expr::VariantConstruct { variant_name: v, .. } if v == variant_name)
                                .then(|| env.declare_local(Type::S32));
                            out.push_str(&format!(
                                "{p4}local.get {value_ptr}\n{p4}i32.const 8\n{p4}i32.sub\n{p4}i32.load\n{p4}i32.const 1\n{p4}i32.eq\n{p4}if\n"
                            ));
                            for (idx, ty, used) in &counted_bindings {
                                if !used {
                                    emit_drop_local(out, &p6, *idx, ty);
                                }
                            }
                            match reuse {
                                Some(tok) => out.push_str(&format!(
                                    "{p6}local.get {value_ptr}\n{p6}local.set {tok}\n"
                                )),
                                None => out.push_str(&format!(
                                    "{p6}local.get {value_ptr}\n{p6}call $__free\n"
                                )),
                            }
                            out.push_str(&format!("{p4}else\n"));
                            for (idx, _, used) in &counted_bindings {
                                if *used {
                                    out.push_str(&format!("{p6}local.get {idx}\n"));
                                    emit_dup(out, &p6);
                                    out.push_str(&format!("{p6}drop\n"));
                                }
                            }
                            emit_drop_local(out, &p6, value_ptr, &expr_ty);
                            if let Some(tok) = reuse {
                                out.push_str(&format!("{p6}i32.const 0\n{p6}local.set {tok}\n"));
                            }
                            out.push_str(&format!("{p4}end\n"));
                            if let Some(tok) = reuse {
                                rc_offer_reuse(&arm.body, tok);
                            }
                        } else if rc_on() && !scrutinee_borrowed {
                            emit_drop_local(out, &format!("{pad}    "), value_ptr, &expr_ty);
                        }
                        // Generate arm body - inherits tail position
                        gen_expr(
                            &arm.body,
                            out,
                            indent + 4,
                            env,
                            signatures,
                            globals,
                            records,
                            variants,
                            is_tail,
                        );

                        // Pop bindings
                        while env.bindings.len() > saved_binding_count {
                            env.pop_binding();
                        }

                        if !is_last {
                            out.push_str(&format!("{}  )\n", pad));
                            out.push_str(&format!("{}  (else\n", pad));
                        } else if num_cases > 1 {
                            out.push_str(&format!("{}  )\n", pad));
                            out.push_str(&format!("{}  (else\n", pad));
                            out.push_str(&format!("{}    unreachable\n", pad));
                            out.push_str(&format!("{}  )\n", pad));
                            out.push_str(&format!("{})\n", pad));
                        }
                    }

                    // Close all the if-else blocks
                    for _ in 0..num_cases.saturating_sub(1) {
                        out.push_str(&format!("{}  )\n", pad));
                        out.push_str(&format!("{})\n", pad));
                    }

                    result_ty
                }
                _ => panic!("match expression must be variant, option, or result"),
            }
        }
        // Option: some - allocate, store discriminant 1, store value
        Expr::Some { inner_type, value } => {
            let size = 4 + type_size(inner_type); // discriminant + payload
            let ptr_local = env.declare_local(Type::S32);

            // ptr = alloc(size)
            emit_alloc_const(out, &pad, size);
            out.push_str(&format!("{}local.set {}\n", pad, ptr_local));

            // Store discriminant = 1 (some)
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const 1\n", pad));
            out.push_str(&format!("{}i32.store\n", pad));

            // Store value at offset 4
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            gen_slot(
                value, out, indent, env, signatures, globals, records, variants,
            );
            let store_instr = match inner_type {
                Type::S32 => "i32.store",
                Type::S64 | Type::U64 => "i64.store",
                Type::F32 => "f32.store",
                Type::F64 => "f64.store",
                _ => "i32.store",
            };
            out.push_str(&format!("{}{}\n", pad, store_instr));

            // Return pointer
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            Type::Option(Box::new(inner_type.clone()))
        }
        // Option: none - allocate, store discriminant 0
        Expr::None { inner_type } => {
            let size = 4 + type_size(inner_type); // discriminant + payload space
            let ptr_local = env.declare_local(Type::S32);

            // ptr = alloc(size)
            emit_alloc_const(out, &pad, size);
            out.push_str(&format!("{}local.set {}\n", pad, ptr_local));

            // Store discriminant = 0 (none)
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const 0\n", pad));
            out.push_str(&format!("{}i32.store\n", pad));

            // Return pointer
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            Type::Option(Box::new(inner_type.clone()))
        }
        // Result: ok - allocate, store discriminant 0, store value
        Expr::Ok {
            ok_type,
            err_type,
            value,
        } => {
            let max_payload = std::cmp::max(type_size(ok_type), type_size(err_type));
            let size = 4 + max_payload; // discriminant + max payload
            let ptr_local = env.declare_local(Type::S32);

            // ptr = alloc(size)
            emit_alloc_const(out, &pad, size);
            out.push_str(&format!("{}local.set {}\n", pad, ptr_local));

            // Store discriminant = 0 (ok)
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const 0\n", pad));
            out.push_str(&format!("{}i32.store\n", pad));

            // Store ok value at offset 4
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            gen_slot(
                value, out, indent, env, signatures, globals, records, variants,
            );
            let store_instr = match ok_type {
                Type::S32 => "i32.store",
                Type::S64 | Type::U64 => "i64.store",
                Type::F32 => "f32.store",
                Type::F64 => "f64.store",
                _ => "i32.store",
            };
            out.push_str(&format!("{}{}\n", pad, store_instr));

            // Return pointer
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            Type::Result(Box::new(ok_type.clone()), Box::new(err_type.clone()))
        }
        // Result: err - allocate, store discriminant 1, store value
        Expr::Err {
            ok_type,
            err_type,
            value,
        } => {
            let max_payload = std::cmp::max(type_size(ok_type), type_size(err_type));
            let size = 4 + max_payload; // discriminant + max payload
            let ptr_local = env.declare_local(Type::S32);

            // ptr = alloc(size)
            emit_alloc_const(out, &pad, size);
            out.push_str(&format!("{}local.set {}\n", pad, ptr_local));

            // Store discriminant = 1 (err)
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const 1\n", pad));
            out.push_str(&format!("{}i32.store\n", pad));

            // Store err value at offset 4
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            gen_slot(
                value, out, indent, env, signatures, globals, records, variants,
            );
            let store_instr = match err_type {
                Type::S32 => "i32.store",
                Type::S64 | Type::U64 => "i64.store",
                Type::F32 => "f32.store",
                Type::F64 => "f64.store",
                _ => "i32.store",
            };
            out.push_str(&format!("{}{}\n", pad, store_instr));

            // Return pointer
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            Type::Result(Box::new(ok_type.clone()), Box::new(err_type.clone()))
        }
        // unit, the empty tuple: nothing on the stack
        Expr::TupleConstruct { values } if values.is_empty() => Type::Tuple(vec![]),
        // Tuple: evaluate values, allocate, store fields contiguously
        Expr::TupleConstruct { values } => {
            // First evaluate each value into a temp local, collecting types
            let mut value_types = Vec::new();
            let mut value_locals = Vec::new();
            for val in values {
                let val_ty = gen_slot(
                    val, out, indent, env, signatures, globals, records, variants,
                );
                let tmp_local = env.declare_local(val_ty.clone());
                out.push_str(&format!("{}local.set {}\n", pad, tmp_local));
                value_locals.push(tmp_local);
                value_types.push(val_ty);
            }

            // Allocate tuple on heap
            let total_size: usize = value_types.iter().map(type_size).sum();
            let ptr_local = env.declare_local(Type::S32);

            emit_alloc_const(out, &pad, total_size);
            out.push_str(&format!("{}local.set {}\n", pad, ptr_local));

            // Store each field from temp locals
            let mut field_offset = 0;
            for (val_ty, val_local) in value_types.iter().zip(value_locals.iter()) {
                out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
                if field_offset > 0 {
                    out.push_str(&format!("{}i32.const {}\n", pad, field_offset));
                    out.push_str(&format!("{}i32.add\n", pad));
                }
                out.push_str(&format!("{}local.get {}\n", pad, val_local));
                let store_instr = match val_ty {
                    Type::S64 | Type::U64 => "i64.store",
                    Type::F32 => "f32.store",
                    Type::F64 => "f64.store",
                    _ => "i32.store", // s32, u8, pointers
                };
                out.push_str(&format!("{}{}\n", pad, store_instr));
                field_offset += type_size(val_ty);
            }

            // Return pointer
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            Type::Tuple(value_types)
        }
        Expr::WithCap { name, cap, body } => {
            // The capability token is a zero-cost i32 witness: mint it as a constant,
            // bind it, and run the body. The linear discipline is purely static.
            let idx = env.declare_local(Type::Resource(cap.clone()));
            out.push_str(&format!("{}i32.const 0\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, idx));
            env.push_binding(name.clone(), idx);
            let body_ty = gen_expr(
                body, out, indent, env, signatures, globals, records, variants, is_tail,
            );
            env.pop_binding();
            body_ty
        }
        Expr::ReleaseCap { value } => {
            // Evaluate the capability (an i32 witness), discard it, yield 0. Releasing
            // is the terminal consumer; at runtime a static witness needs no teardown.
            gen_expr(
                value, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}drop\n", pad));
            out.push_str(&format!("{}i32.const 0\n", pad));
            Type::S32
        }
        Expr::BorrowCap { name } => {
            // A borrow is the same i32 witness as the capability; just load it.
            let (idx, ty) = env.lookup(name);
            out.push_str(&format!("{}local.get {}\n", pad, idx));
            Type::Borrow(Box::new(ty))
        }
        // List: new - allocate header (len=0, cap=0, data=null)
        Expr::ListNew { elem_type } => {
            let header_size = 12; // 4 bytes len + 4 bytes cap + 4 bytes data ptr
            let ptr_local = env.declare_local(Type::S32);

            // ptr = alloc(header_size)
            emit_alloc_const(out, &pad, header_size);
            out.push_str(&format!("{}local.set {}\n", pad, ptr_local));

            // Store len = 0
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const 0\n", pad));
            out.push_str(&format!("{}i32.store\n", pad));

            // Store cap = 0
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}i32.const 0\n", pad));
            out.push_str(&format!("{}i32.store\n", pad));

            // Store data = 0 (null)
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            out.push_str(&format!("{}i32.const 8\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}i32.const 0\n", pad));
            out.push_str(&format!("{}i32.store\n", pad));

            // Return pointer
            out.push_str(&format!("{}local.get {}\n", pad, ptr_local));
            Type::List(Box::new(elem_type.clone()))
        }
        // List: push - in place, amortized: when len == cap, grow the data
        // buffer by doubling; then store into spare capacity.
        Expr::ListPush { list, value } | Expr::ListPushInPlace { list, value } => {
            let in_place = matches!(expr_node, Expr::ListPushInPlace { .. });
            let borrowed = in_place && rc_borrow_read(list, &[value], &|n| env.is_borrowed(n));
            let list_ty = gen_expr(
                list, out, indent, env, signatures, globals, records, variants, false,
            );
            let elem_type = match &list_ty {
                Type::List(inner) => inner.as_ref().clone(),
                _ => panic!("list-push expects a list"),
            };
            let elem_size = type_size(&elem_type);
            let list_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.set {}\n", pad, list_local));

            // Evaluate both operands before reading or changing the list header.
            // The value expression can itself push into this same list.
            gen_slot(
                value, out, indent, env, signatures, globals, records, variants,
            );
            let value_local = env.declare_local(elem_type.clone());
            out.push_str(&format!("{}local.set {}\n", pad, value_local));

            // RC (§3.4): write in place only when this is the list's only
            // reference; otherwise push into a copy (see emit_list_copy).
            // list-push! writes in place whatever the count.
            if rc_on() && !in_place {
                out.push_str(&format!(
                    "{pad}local.get {list_local}\n{pad}i32.const 8\n{pad}i32.sub\n{pad}i32.load\n{pad}i32.const 1\n{pad}i32.ne\n{pad}if\n"
                ));
                let copy = emit_list_copy(out, &format!("{pad}  "), env, list_local, &elem_type);
                out.push_str(&format!(
                    "{pad}  local.get {copy}\n{pad}  local.set {list_local}\n{pad}end\n"
                ));
            }

            // Get current len
            let len_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, list_local));
            out.push_str(&format!("{}i32.load\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, len_local));

            // Grow when len >= cap (unsigned). A header's cap never exceeds the
            // slots its data buffer holds: list-new writes 0, decoders write len.
            let new_cap_local = env.declare_local(Type::S32);
            let new_data_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, len_local));
            out.push_str(&format!("{}local.get {}\n", pad, list_local));
            out.push_str(&format!("{}i32.load offset=4\n", pad));
            out.push_str(&format!("{}i32.ge_u\n", pad));
            out.push_str(&format!("{}if\n", pad));

            // new_cap = len == 0 ? 1 : len * 2
            out.push_str(&format!("{}  i32.const 1\n", pad));
            out.push_str(&format!("{}  local.get {}\n", pad, len_local));
            out.push_str(&format!("{}  i32.const 1\n", pad));
            out.push_str(&format!("{}  i32.shl\n", pad));
            out.push_str(&format!("{}  local.get {}\n", pad, len_local));
            out.push_str(&format!("{}  i32.eqz\n", pad));
            out.push_str(&format!("{}  select\n", pad));
            out.push_str(&format!("{}  local.set {}\n", pad, new_cap_local));

            // new_data = alloc(new_cap * elem_size)
            out.push_str(&format!("{}  local.get {}\n", pad, new_cap_local));
            out.push_str(&format!("{}  i32.const {}\n", pad, elem_size));
            out.push_str(&format!("{}  i32.mul\n", pad));
            out.push_str(&format!("{}  call $__alloc\n", pad));
            out.push_str(&format!("{}  local.set {}\n", pad, new_data_local));

            // The block may hold more than asked (its size class): use it all.
            // new_cap = (block size - header) / elem_size. With power-of-two
            // blocks this keeps doubling inside one bucket instead of overflowing
            // into the next because of the header.
            out.push_str(&format!("{}  local.get {}\n", pad, new_data_local));
            out.push_str(&format!("{}  i32.const {}\n", pad, BLOCK_HEADER - 4));
            out.push_str(&format!("{}  i32.sub\n", pad));
            out.push_str(&format!("{}  i32.load\n", pad));
            out.push_str(&format!("{}  i32.const {}\n", pad, BLOCK_HEADER));
            out.push_str(&format!("{}  i32.sub\n", pad));
            out.push_str(&format!("{}  i32.const {}\n", pad, elem_size));
            out.push_str(&format!("{}  i32.div_u\n", pad));
            out.push_str(&format!("{}  local.set {}\n", pad, new_cap_local));

            // memory.copy(new_data, old_data, len * elem_size)
            out.push_str(&format!("{}  local.get {}\n", pad, new_data_local));
            out.push_str(&format!("{}  local.get {}\n", pad, list_local));
            out.push_str(&format!("{}  i32.load offset=8\n", pad));
            out.push_str(&format!("{}  local.get {}\n", pad, len_local));
            out.push_str(&format!("{}  i32.const {}\n", pad, elem_size));
            out.push_str(&format!("{}  i32.mul\n", pad));
            out.push_str(&format!("{}  memory.copy\n", pad));

            // Free the old buffer. Only this header points at it: headers are
            // never copied, and every data buffer is its own block (or 0, which
            // $__free ignores).
            out.push_str(&format!("{}  local.get {}\n", pad, list_local));
            out.push_str(&format!("{}  i32.load offset=8\n", pad));
            out.push_str(&format!("{}  call $__free\n", pad));

            // Update list header: cap = new_cap, data = new_data
            out.push_str(&format!("{}  local.get {}\n", pad, list_local));
            out.push_str(&format!("{}  local.get {}\n", pad, new_cap_local));
            out.push_str(&format!("{}  i32.store offset=4\n", pad));
            out.push_str(&format!("{}  local.get {}\n", pad, list_local));
            out.push_str(&format!("{}  local.get {}\n", pad, new_data_local));
            out.push_str(&format!("{}  i32.store offset=8\n", pad));
            out.push_str(&format!("{}end\n", pad));

            // Store new value at data + len * elem_size
            out.push_str(&format!("{}local.get {}\n", pad, list_local));
            out.push_str(&format!("{}i32.load offset=8\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, len_local));
            out.push_str(&format!("{}i32.const {}\n", pad, elem_size));
            out.push_str(&format!("{}i32.mul\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, value_local));
            let store_instr = match &elem_type {
                Type::S32 => "i32.store",
                Type::S64 | Type::U64 => "i64.store",
                Type::F32 => "f32.store",
                Type::F64 => "f64.store",
                _ => "i32.store",
            };
            out.push_str(&format!("{}{}\n", pad, store_instr));

            // Update list header: len = len + 1
            out.push_str(&format!("{}local.get {}\n", pad, list_local));
            out.push_str(&format!("{}local.get {}\n", pad, len_local));
            out.push_str(&format!("{}i32.const 1\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}i32.store\n", pad));

            if in_place {
                // list-push! gives the new length and drops its operand.
                if rc_on() && !borrowed {
                    emit_drop_local(out, &pad, list_local, &list_ty);
                }
                out.push_str(&format!(
                    "{pad}local.get {len_local}\n{pad}i32.const 1\n{pad}i32.add\n"
                ));
                return Type::S32;
            }

            // Return the list pointer
            out.push_str(&format!("{}local.get {}\n", pad, list_local));
            list_ty
        }
        // list-set!: store over element `index` in place, whatever the list's
        // count, and drop the element it replaces. Traps when `index` is out
        // of range. Gives the list's length.
        Expr::ListSetInPlace { list, index, value } => {
            let borrowed = rc_borrow_read(list, &[index, value], &|n| env.is_borrowed(n));
            let list_ty = gen_expr(
                list, out, indent, env, signatures, globals, records, variants, false,
            );
            let elem_type = match &list_ty {
                Type::List(inner) => inner.as_ref().clone(),
                _ => panic!("list-set! expects a list"),
            };
            let elem_size = type_size(&elem_type);
            let list_local = env.declare_local(Type::S32);
            out.push_str(&format!("{pad}local.set {list_local}\n"));
            gen_expr(
                index, out, indent, env, signatures, globals, records, variants, false,
            );
            let index_local = env.declare_local(Type::S32);
            out.push_str(&format!("{pad}local.set {index_local}\n"));
            gen_slot(
                value, out, indent, env, signatures, globals, records, variants,
            );
            let value_local = env.declare_local(elem_type.clone());
            out.push_str(&format!("{pad}local.set {value_local}\n"));

            emit_index_check(out, &pad, index_local, list_local);
            let addr_local = env.declare_local(Type::S32);
            out.push_str(&format!(
                "{pad}local.get {list_local}\n{pad}i32.load offset=8\n{pad}local.get {index_local}\n{pad}i32.const {elem_size}\n{pad}i32.mul\n{pad}i32.add\n{pad}local.set {addr_local}\n"
            ));
            let (load_instr, store_instr) = match &elem_type {
                Type::S64 | Type::U64 => ("i64.load", "i64.store"),
                Type::F32 => ("f32.load", "f32.store"),
                Type::F64 => ("f64.load", "f64.store"),
                _ => ("i32.load", "i32.store"),
            };
            let counted = rc_on() && is_counted(&elem_type);
            let old_local = env.declare_local(elem_type.clone());
            if counted {
                out.push_str(&format!(
                    "{pad}local.get {addr_local}\n{pad}{load_instr}\n{pad}local.set {old_local}\n"
                ));
            }
            out.push_str(&format!(
                "{pad}local.get {addr_local}\n{pad}local.get {value_local}\n{pad}{store_instr}\n"
            ));
            if counted {
                emit_drop_local(out, &pad, old_local, &elem_type);
            }
            out.push_str(&format!("{pad}local.get {list_local}\n{pad}i32.load\n"));
            if rc_on() && !borrowed {
                emit_drop_local(out, &pad, list_local, &list_ty);
            }
            Type::S32
        }
        // list-truncate!: drop the elements from `len` on and shorten the list
        // in place, whatever its count. A `len` at or past the end changes
        // nothing; a negative one counts as 0. Gives the list's length.
        Expr::ListTruncateInPlace { list, len } => {
            let borrowed = rc_borrow_read(list, &[len], &|n| env.is_borrowed(n));
            let list_ty = gen_expr(
                list, out, indent, env, signatures, globals, records, variants, false,
            );
            let elem_type = match &list_ty {
                Type::List(inner) => inner.as_ref().clone(),
                _ => panic!("list-truncate! expects a list"),
            };
            let elem_size = type_size(&elem_type);
            let list_local = env.declare_local(Type::S32);
            out.push_str(&format!("{pad}local.set {list_local}\n"));
            gen_expr(
                len, out, indent, env, signatures, globals, records, variants, false,
            );
            let new_len = env.declare_local(Type::S32);
            out.push_str(&format!(
                "{pad}local.set {new_len}\n{pad}i32.const 0\n{pad}local.get {new_len}\n{pad}local.get {new_len}\n{pad}i32.const 0\n{pad}i32.lt_s\n{pad}select\n{pad}local.set {new_len}\n"
            ));
            let cur = env.declare_local(Type::S32);
            out.push_str(&format!(
                "{pad}local.get {list_local}\n{pad}i32.load\n{pad}local.set {cur}\n"
            ));
            out.push_str(&format!(
                "{pad}local.get {new_len}\n{pad}local.get {cur}\n{pad}i32.lt_u\n{pad}if\n"
            ));
            if rc_on() && is_counted(&elem_type) {
                // Drop the last element while cur > new_len.
                out.push_str(&format!(
                    "{pad}  block\n{pad}    loop\n{pad}      local.get {cur}\n{pad}      local.get {new_len}\n{pad}      i32.le_u\n{pad}      br_if 1\n                     {pad}      local.get {cur}\n{pad}      i32.const 1\n{pad}      i32.sub\n{pad}      local.set {cur}\n                     {pad}      local.get {list_local}\n{pad}      i32.load offset=8\n{pad}      local.get {cur}\n{pad}      i32.const {elem_size}\n{pad}      i32.mul\n{pad}      i32.add\n{pad}      i32.load\n"
                ));
                emit_drop(out, &format!("{pad}      "), &elem_type);
                out.push_str(&format!("{pad}      br 0\n{pad}    end\n{pad}  end\n"));
            }
            out.push_str(&format!(
                "{pad}  local.get {list_local}\n{pad}  local.get {new_len}\n{pad}  i32.store\n{pad}end\n"
            ));
            out.push_str(&format!("{pad}local.get {list_local}\n{pad}i32.load\n"));
            if rc_on() && !borrowed {
                emit_drop_local(out, &pad, list_local, &list_ty);
            }
            Type::S32
        }
        // List: get - load element at index
        Expr::ListGet { list, index } => {
            let elem_borrowed = rc_take_borrow(expr_node);
            let borrowed = rc_borrow_read(list, &[index], &|n| env.is_borrowed(n));
            let list_ty = gen_expr(
                list, out, indent, env, signatures, globals, records, variants, false,
            );
            let elem_type = match &list_ty {
                Type::List(inner) => inner.as_ref().clone(),
                _ => panic!("list-get expects a list"),
            };
            let elem_size = type_size(&elem_type);
            let list_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.set {}\n", pad, list_local));

            // Evaluate index
            gen_expr(
                index, out, indent, env, signatures, globals, records, variants, false,
            );
            let index_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.set {}\n", pad, index_local));
            emit_index_check(out, &pad, index_local, list_local);

            // Load data pointer
            out.push_str(&format!("{}local.get {}\n", pad, list_local));
            out.push_str(&format!("{}i32.const 8\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}i32.load\n", pad));

            // Add index * elem_size
            out.push_str(&format!("{}local.get {}\n", pad, index_local));
            out.push_str(&format!("{}i32.const {}\n", pad, elem_size));
            out.push_str(&format!("{}i32.mul\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));

            // Load element
            let load_instr = match &elem_type {
                Type::S32 => "i32.load",
                Type::S64 | Type::U64 => "i64.load",
                Type::F32 => "f32.load",
                Type::F64 => "f64.load",
                _ => "i32.load",
            };
            out.push_str(&format!("{}{}\n", pad, load_instr));
            if rc_on() {
                if is_counted(&elem_type) && !elem_borrowed {
                    emit_dup(out, &pad);
                }
                if !borrowed {
                    emit_drop_local(out, &pad, list_local, &list_ty);
                }
            }
            emit_unit_drop(out, &pad, &elem_type);
            elem_type
        }
        // List: len - return length
        Expr::ListLen { list } => {
            let borrowed = rc_borrow_read(list, &[], &|n| env.is_borrowed(n));
            let operand_ty = gen_expr(
                list, out, indent, env, signatures, globals, records, variants, false,
            );
            let operand = (rc_on() && !borrowed).then(|| {
                let l = env.declare_local(Type::S32);
                out.push_str(&format!("{}local.tee {}\n", pad, l));
                l
            });
            // Load len field at offset 0
            out.push_str(&format!("{}i32.load\n", pad));
            if let Some(l) = operand {
                emit_drop_local(out, &pad, l, &operand_ty.clone());
            }
            Type::S32
        }
        // String: len - return length
        Expr::StringLen { string } => {
            let borrowed = rc_borrow_read(string, &[], &|n| env.is_borrowed(n));
            gen_expr(
                string, out, indent, env, signatures, globals, records, variants, false,
            );
            let operand = (rc_on() && !borrowed).then(|| {
                let l = env.declare_local(Type::S32);
                out.push_str(&format!("{}local.tee {}\n", pad, l));
                l
            });
            // Load len field at offset 0 (string layout: 4 bytes len + data)
            out.push_str(&format!("{}i32.load\n", pad));
            if let Some(l) = operand {
                emit_drop_local(out, &pad, l, &Type::Str);
            }
            Type::S32
        }
        // String: ref - get byte at index
        Expr::StringRef { string, index } => {
            // String layout: 4 bytes len + data bytes
            // Result: byte at (string_ptr + 4 + index)
            let borrowed = rc_borrow_read(string, &[index], &|n| env.is_borrowed(n));
            gen_expr(
                string, out, indent, env, signatures, globals, records, variants, false,
            );
            let str_local = env.declare_local(Type::S32);
            out.push_str(&format!("{pad}local.set {str_local}\n"));
            gen_expr(
                index, out, indent, env, signatures, globals, records, variants, false,
            );
            let index_local = env.declare_local(Type::S32);
            out.push_str(&format!("{pad}local.set {index_local}\n"));
            emit_index_check(out, &pad, index_local, str_local);
            out.push_str(&format!(
                "{pad}local.get {str_local}\n{pad}local.get {index_local}\n{pad}i32.add\n{pad}i32.load8_u offset=4\n"
            ));
            if rc_on() && !borrowed {
                emit_drop_local(out, &pad, str_local, &Type::Str);
            }
            Type::S32
        }
        // String: substring - extract portion of string
        Expr::Substring { string, start, end } => {
            // Evaluate string pointer
            let str_local = env.declare_local(Type::S32);
            let borrowed_str_local = rc_borrow_read(string, &[start, end], &|n| env.is_borrowed(n));
            gen_expr(
                string, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, str_local));

            // Evaluate start index
            let start_local = env.declare_local(Type::S32);
            gen_expr(
                start, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, start_local));

            // Evaluate end index
            let end_local = env.declare_local(Type::S32);
            gen_expr(
                end, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, end_local));

            // start <= end <= length, unsigned: a negative bound is past any length.
            out.push_str(&format!(
                "{pad}local.get {start_local}\n{pad}local.get {end_local}\n{pad}i32.gt_u\n{pad}local.get {end_local}\n{pad}local.get {str_local}\n{pad}i32.load\n{pad}i32.gt_u\n{pad}i32.or\n{pad}if\n{pad}  call $__granite_index_out_of_bounds\n{pad}end\n"
            ));

            // Calculate new length: end - start
            let new_len_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, end_local));
            out.push_str(&format!("{}local.get {}\n", pad, start_local));
            out.push_str(&format!("{}i32.sub\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, new_len_local));

            // Allocate space for new string: 4 bytes len + new_len bytes
            let new_ptr_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, new_len_local));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}call $__alloc\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, new_ptr_local));

            // Store new length at new_ptr
            out.push_str(&format!("{}local.get {}\n", pad, new_ptr_local));
            out.push_str(&format!("{}local.get {}\n", pad, new_len_local));
            out.push_str(&format!("{}i32.store\n", pad));

            // Copy bytes using memory.copy
            // dst: new_ptr + 4
            // src: str_local + 4 + start
            // len: new_len
            out.push_str(&format!("{}local.get {}\n", pad, new_ptr_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, str_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, start_local));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, new_len_local));
            out.push_str(&format!("{}memory.copy\n", pad));

            // Return new string pointer
            out.push_str(&format!("{}local.get {}\n", pad, new_ptr_local));
            if rc_on() && !borrowed_str_local {
                emit_drop_local(out, &pad, str_local, &Type::Str);
            }
            Type::Str
        }
        // String: append - concatenate two strings
        Expr::AnyFromS32 { value } => {
            // Build a len-prefixed CGRF blob [len:u32][16B header][S32 node] for n.
            // The payload S32 node sits at cgrf offset 16 (header) + 8 (node header).
            let n_local = env.declare_local(Type::S32);
            gen_expr(
                value, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, n_local));
            let ptr = env.declare_local(Type::S32);
            // Allocate 32 bytes (4 len prefix + 28 CGRF scalar value).
            emit_alloc_const(out, &pad, 32);
            out.push_str(&format!("{}local.set {}\n", pad, ptr));
            // A little helper writes `local.get ptr; i32.const v; <instr> offset=o`.
            {
                let mut w = |v: String, instr: &str, o: u32| {
                    out.push_str(&format!("{}local.get {}\n", pad, ptr));
                    out.push_str(&format!("{}{}\n", pad, v));
                    out.push_str(&format!("{}{} offset={}\n", pad, instr, o));
                };
                w("i32.const 28".into(), "i32.store", 0); // len prefix = CGRF byte length
                w(format!("i32.const {}", CGRF_MAGIC), "i32.store", 4);
                w(format!("i32.const {}", CGRF_VERSION), "i32.store16", 8);
                w("i32.const 0".into(), "i32.store16", 10); // flags
                w("i32.const 1".into(), "i32.store", 12); // node_count
                w("i32.const 0".into(), "i32.store", 16); // root index
                w(format!("i32.const {}", CGRF_S32), "i32.store8", 20); // node kind
                w("i32.const 0".into(), "i32.store8", 21); // node flags
                w("i32.const 0".into(), "i32.store16", 22); // reserved
                w("i32.const 4".into(), "i32.store", 24); // payload_len
                w(format!("local.get {}", n_local), "i32.store", 28); // payload value
            }
            // Result: the `any` pointer.
            out.push_str(&format!("{}local.get {}\n", pad, ptr));
            Type::Any
        }
        Expr::AnyToS32 { value } => {
            // The S32 payload sits at blob+28 (4 len prefix + 16 header + 8 node header).
            let borrowed = rc_borrow_read(value, &[], &|n| env.is_borrowed(n));
            gen_expr(
                value, out, indent, env, signatures, globals, records, variants, false,
            );
            let operand = (rc_on() && !borrowed).then(|| {
                let l = env.declare_local(Type::S32);
                out.push_str(&format!("{}local.tee {}\n", pad, l));
                l
            });
            out.push_str(&format!("{}i32.load offset=28\n", pad));
            if let Some(l) = operand {
                emit_drop_local(out, &pad, l, &Type::Any);
            }
            Type::S32
        }
        Expr::AnyFromString { value } => {
            // Build a len-prefixed CGRF String node blob [len:u32][16B header][node]
            // for s. A Wisp string is a pointer to [len:u32][bytes], and the CGRF
            // string payload (at cgrf offset 24) is the same [len:u32][bytes]
            // layout, so the byte copy is a straight memcpy of the string body.
            let s_local = env.declare_local(Type::S32);
            let borrowed_s_local = rc_borrow_read(value, &[], &|n| env.is_borrowed(n));
            gen_expr(
                value, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, s_local));
            let slen = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, s_local));
            out.push_str(&format!("{}i32.load\n", pad)); // string byte length
            out.push_str(&format!("{}local.set {}\n", pad, slen));
            let ptr = env.declare_local(Type::S32);
            // Allocate 32 + slen bytes (4 len prefix + 28 CGRF fixed + bytes).
            out.push_str(&format!("{}i32.const 32\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, slen));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}call $__alloc\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, ptr));
            // Fixed header fields.
            {
                let mut w = |v: String, instr: &str, o: u32| {
                    out.push_str(&format!("{}local.get {}\n", pad, ptr));
                    out.push_str(&format!("{}{}\n", pad, v));
                    out.push_str(&format!("{}{} offset={}\n", pad, instr, o));
                };
                w(format!("i32.const {}", CGRF_MAGIC), "i32.store", 4);
                w(format!("i32.const {}", CGRF_VERSION), "i32.store16", 8);
                w("i32.const 0".into(), "i32.store16", 10); // flags
                w("i32.const 1".into(), "i32.store", 12); // node_count
                w("i32.const 0".into(), "i32.store", 16); // root index
                w(format!("i32.const {}", CGRF_STRING), "i32.store8", 20); // node kind
                w("i32.const 0".into(), "i32.store8", 21); // node flags
                w("i32.const 0".into(), "i32.store16", 22); // reserved
            }
            // Dynamic fields: len prefix (28 + slen), payload_len (4 + slen),
            // and the CGRF string length field.
            out.push_str(&format!("{}local.get {}\n", pad, ptr)); // len prefix @0
            out.push_str(&format!("{}i32.const 28\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, slen));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}i32.store\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, ptr)); // payload_len @24
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, slen));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}i32.store offset=24\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, ptr)); // string length @28
            out.push_str(&format!("{}local.get {}\n", pad, slen));
            out.push_str(&format!("{}i32.store offset=28\n", pad));
            // Copy the string bytes: dest = ptr+32, src = s+4, len = slen.
            out.push_str(&format!("{}local.get {}\n", pad, ptr));
            out.push_str(&format!("{}i32.const 32\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, s_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, slen));
            out.push_str(&format!("{}memory.copy\n", pad));
            // Result: the `any` pointer.
            out.push_str(&format!("{}local.get {}\n", pad, ptr));
            if rc_on() && !borrowed_s_local {
                emit_drop_local(out, &pad, s_local, &Type::Str);
            }
            Type::Any
        }
        Expr::AnyToString { value } => {
            // A CGRF string payload [len:u32][bytes] sits at blob+28, the shape of a
            // Wisp string: copy it out (§3.6), then drop the blob.
            let borrowed = rc_borrow_read(value, &[], &|n| env.is_borrowed(n));
            gen_expr(
                value, out, indent, env, signatures, globals, records, variants, false,
            );
            let blob = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.tee {}\n", pad, blob));
            out.push_str(&format!("{}i32.const 28\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            emit_copy_len_prefixed(out, &pad, env);
            if rc_on() && !borrowed {
                emit_drop_local(out, &pad, blob, &Type::Any);
            }
            Type::Str
        }
        Expr::HeapAlloc { size } => {
            // Allocate on the compiler's bump heap so byte buffers the interpreter
            // builds share the same heap as the boundary codec's allocations.
            gen_expr(
                size, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}call $__alloc\n", pad));
            if rc_debug() {
                emit_mark_raw(out, &pad, env);
            }
            Type::S32
        }
        Expr::HeapFree { ptr } => {
            gen_expr(
                ptr, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}call $__free\n{}i32.const 0\n", pad, pad));
            Type::S32
        }
        Expr::HeapStats => {
            out.push_str(&format!("{}call $__heap_stats\n", pad));
            Type::S32
        }
        Expr::AnyAddr { value } | Expr::StringAddr { value } => {
            // An `any` or a string is already the i32 address of its blob or of
            // [len][bytes]. RC: the address is a borrow, valid while the object is
            // alive, so the object is kept alive to the end of the enclosing `let`
            // body or function (§3.6).
            let ty = gen_expr(
                value, out, indent, env, signatures, globals, records, variants, false,
            );
            if rc_on() {
                let l = env.declare_local(Type::S32);
                out.push_str(&format!("{}local.tee {}\n", pad, l));
                rc_keep_alive(l, ty);
            }
            Type::S32
        }
        Expr::AnyFromAddr { value } | Expr::StringFromAddr { value } => {
            // Copy [len:u32][len bytes] at the address into a new object: an `any`
            // blob and a string have that shape. A copy, so the object never points
            // into memory it does not own (§3.6).
            gen_expr(
                value, out, indent, env, signatures, globals, records, variants, false,
            );
            emit_copy_len_prefixed(out, &pad, env);
            if matches!(expr, Expr::AnyFromAddr { .. }) {
                Type::Any
            } else {
                Type::Str
            }
        }
        Expr::RawInvoke {
            module,
            import,
            value,
        } => {
            // args-any is a len-prefixed CGRF blob [len:u32][cgrf]. Pass its bytes
            // straight to the import's raw CGRF entry point, then wrap the returned
            // CGRF (out_ptr,out_len) back into an `any` blob — the same shape the
            // import wrapper uses for an `any` result.
            let raw_sym = raw_import_symbol(module, import);
            let blob = env.declare_local(Type::S32);
            gen_expr(
                value, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, blob));
            let slots = env.declare_local(Type::S32);
            out.push_str(&format!(
                "{}i32.const 8\n{}call $__alloc\n{}local.set {}\n",
                pad, pad, pad, slots
            ));
            out.push_str(&format!(
                "{pad}local.get {slots}\n{pad}i64.const 0\n{pad}i64.store\n"
            ));
            // $__raw_<import>(blob+4, load(blob), slots, slots+4)
            out.push_str(&format!(
                "{}local.get {}\n{}i32.const 4\n{}i32.add\n",
                pad, blob, pad, pad
            ));
            out.push_str(&format!("{}local.get {}\n{}i32.load\n", pad, blob, pad));
            out.push_str(&format!("{}local.get {}\n", pad, slots));
            out.push_str(&format!(
                "{}local.get {}\n{}i32.const 4\n{}i32.add\n",
                pad, slots, pad, pad
            ));
            let status = env.declare_local(Type::S32);
            out.push_str(&format!(
                "{}call ${}\n{}local.set {}\n",
                pad, raw_sym, pad, status
            ));
            let any_len = env.declare_local(Type::S32);
            out.push_str(&format!(
                "{}local.get {}\n{}i32.const 4\n{}i32.add\n{}i32.load\n{}local.set {}\n",
                pad, slots, pad, pad, pad, pad, any_len
            )); // out_len
            let res = env.declare_local(Type::S32);
            out.push_str(&format!(
                "{}local.get {}\n{}i32.const 4\n{}i32.add\n{}call $__alloc\n{}local.set {}\n",
                pad, any_len, pad, pad, pad, pad, res
            ));
            out.push_str(&format!(
                "{}local.get {}\n{}local.get {}\n{}i32.store\n",
                pad, res, pad, any_len, pad
            )); // len prefix
            // copy cgrf: dest=res+4, src=out_ptr (load slots), len=any_len
            out.push_str(&format!(
                "{}local.get {}\n{}i32.const 4\n{}i32.add\n",
                pad, res, pad, pad
            ));
            out.push_str(&format!("{}local.get {}\n{}i32.load\n", pad, slots, pad)); // out_ptr
            out.push_str(&format!(
                "{}local.get {}\n{}memory.copy\n",
                pad, any_len, pad
            ));
            // Same ownership rule as the import wrapper: status 1 means the
            // result buffer came from our `__pack_alloc`. RC: the argument blob is
            // consumed.
            if rc_on() {
                emit_drop_local(out, &pad, blob, &Type::Any);
            }
            out.push_str(&format!(
                "{pad}local.get {status}\n{pad}i32.const 1\n{pad}i32.eq\n{pad}if\n\
                 {pad}  local.get {slots}\n{pad}  i32.load\n{pad}  call $__free\n{pad}end\n\
                 {pad}local.get {slots}\n{pad}call $__free\n"
            ));
            out.push_str(&format!("{}local.get {}\n", pad, res));
            Type::Any
        }
        Expr::StringAppend { left, right } => {
            // Evaluate left string pointer
            let left_local = env.declare_local(Type::S32);
            let borrowed_left_local = rc_borrow_read(left, &[right], &|n| env.is_borrowed(n));
            gen_expr(
                left, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, left_local));

            // Evaluate right string pointer
            let right_local = env.declare_local(Type::S32);
            let borrowed_right_local = rc_borrow_read(right, &[], &|n| env.is_borrowed(n));
            gen_expr(
                right, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, right_local));

            // Get left length
            let left_len_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, left_local));
            out.push_str(&format!("{}i32.load\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, left_len_local));

            // Get right length
            let right_len_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, right_local));
            out.push_str(&format!("{}i32.load\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, right_len_local));

            // Calculate total length
            let total_len_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, left_len_local));
            out.push_str(&format!("{}local.get {}\n", pad, right_len_local));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, total_len_local));

            // RC (§3.4): a left string held only here, in a block with room,
            // takes the right one's bytes in place. Otherwise the new string gets
            // half again the room it needs, so the next append to it fits.
            let new_ptr_local = env.declare_local(Type::S32);
            let grow = rc_on() && !borrowed_left_local;
            let in_place = env.declare_local(Type::S32);
            if grow {
                let floor = heap_floor();
                out.push_str(&format!(
                    "{pad}local.get {left_local}\n{pad}i32.const {floor}\n{pad}i32.ge_u\n{pad}if (result i32)\n\
                     {pad}  local.get {left_local}\n{pad}  i32.const 8\n{pad}  i32.sub\n{pad}  i32.load\n{pad}  i32.const 1\n{pad}  i32.eq\n\
                     {pad}  local.get {left_local}\n{pad}  i32.const 4\n{pad}  i32.sub\n{pad}  i32.load\n{pad}  i32.const {hdr}\n{pad}  i32.sub\n\
                     {pad}  local.get {total_len_local}\n{pad}  i32.const 4\n{pad}  i32.add\n{pad}  i32.ge_u\n{pad}  i32.and\n\
                     {pad}else\n{pad}  i32.const 0\n{pad}end\n{pad}local.set {in_place}\n",
                    hdr = BLOCK_HEADER,
                ));
            }
            out.push_str(&format!("{pad}local.get {in_place}\n{pad}if\n"));
            // In place: append the right bytes after the left ones.
            out.push_str(&format!(
                "{pad}  local.get {left_local}\n{pad}  local.set {new_ptr_local}\n\
                 {pad}  local.get {left_local}\n{pad}  local.get {total_len_local}\n{pad}  i32.store\n\
                 {pad}  local.get {left_local}\n{pad}  i32.const 4\n{pad}  i32.add\n{pad}  local.get {left_len_local}\n{pad}  i32.add\n\
                 {pad}  local.get {right_local}\n{pad}  i32.const 4\n{pad}  i32.add\n{pad}  local.get {right_len_local}\n{pad}  memory.copy\n{pad}else\n"
            ));
            let inner = format!("{pad}  ");
            // Copy: allocate space for the new string, 4 bytes len + total_len bytes
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, total_len_local));
            out.push_str(&format!("{}i32.add\n", pad));
            if grow {
                // size + size / 2
                out.push_str(&format!("{pad}local.tee {new_ptr_local}\n{pad}local.get {new_ptr_local}\n{pad}i32.const 1\n{pad}i32.shr_u\n{pad}i32.add\n"));
            }
            out.push_str(&format!("{}call $__alloc\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, new_ptr_local));

            // Store total length at new_ptr
            out.push_str(&format!("{}local.get {}\n", pad, new_ptr_local));
            out.push_str(&format!("{}local.get {}\n", pad, total_len_local));
            out.push_str(&format!("{}i32.store\n", pad));

            // Copy left string bytes
            // dst: new_ptr + 4
            // src: left_local + 4
            // len: left_len
            out.push_str(&format!("{}local.get {}\n", pad, new_ptr_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, left_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, left_len_local));
            out.push_str(&format!("{}memory.copy\n", pad));

            // Copy right string bytes
            // dst: new_ptr + 4 + left_len
            // src: right_local + 4
            // len: right_len
            out.push_str(&format!("{}local.get {}\n", pad, new_ptr_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, left_len_local));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, right_local));
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, right_len_local));
            out.push_str(&format!("{}memory.copy\n", pad));

            out.push_str(&format!("{pad}end\n"));

            // Return new string pointer
            out.push_str(&format!("{}local.get {}\n", pad, new_ptr_local));
            if rc_on() {
                if !borrowed_left_local {
                    // In place, the left string is the result.
                    out.push_str(&format!(
                        "{pad}local.get {in_place}\n{pad}i32.eqz\n{pad}if\n"
                    ));
                    emit_drop_local(out, &inner, left_local, &Type::Str);
                    out.push_str(&format!("{pad}end\n"));
                }
                if !borrowed_right_local {
                    emit_drop_local(out, &pad, right_local, &Type::Str);
                }
            }
            Type::Str
        }
        // String: equality - compare two strings
        Expr::StringEq { left, right } => {
            // Evaluate left string pointer
            let left_local = env.declare_local(Type::S32);
            let borrowed_left_local = rc_borrow_read(left, &[right], &|n| env.is_borrowed(n));
            gen_expr(
                left, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, left_local));

            // Evaluate right string pointer
            let right_local = env.declare_local(Type::S32);
            let borrowed_right_local = rc_borrow_read(right, &[], &|n| env.is_borrowed(n));
            gen_expr(
                right, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, right_local));

            // Get left length
            let left_len_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, left_local));
            out.push_str(&format!("{}i32.load\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, left_len_local));

            // Get right length
            let right_len_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, right_local));
            out.push_str(&format!("{}i32.load\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, right_len_local));

            // First check if lengths are equal
            // If lengths differ, strings can't be equal
            // Use block/br structure for early return on length mismatch
            out.push_str(&format!("{}block (result i32) ;; string-eq outer\n", pad));
            out.push_str(&format!("{}  local.get {}\n", pad, left_len_local));
            out.push_str(&format!("{}  local.get {}\n", pad, right_len_local));
            out.push_str(&format!("{}  i32.ne\n", pad));
            out.push_str(&format!("{}  if (result i32)\n", pad));
            out.push_str(&format!("{}    i32.const 0\n", pad)); // lengths differ, not equal
            out.push_str(&format!("{}  else\n", pad));
            // Lengths match, compare byte by byte using loop
            let idx_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}    i32.const 0\n", pad));
            out.push_str(&format!("{}    local.set {}\n", pad, idx_local));
            out.push_str(&format!(
                "{}    block (result i32) ;; comparison result\n",
                pad
            ));
            out.push_str(&format!("{}      loop ;; compare loop\n", pad));
            // Check if idx >= len (done comparing)
            out.push_str(&format!("{}        local.get {}\n", pad, idx_local));
            out.push_str(&format!("{}        local.get {}\n", pad, left_len_local));
            out.push_str(&format!("{}        i32.ge_u\n", pad));
            out.push_str(&format!("{}        if\n", pad));
            out.push_str(&format!("{}          i32.const 1\n", pad)); // all bytes match
            out.push_str(&format!("{}          br 2 ;; exit with 1\n", pad));
            out.push_str(&format!("{}        end\n", pad));
            // Compare bytes at idx
            out.push_str(&format!("{}        local.get {}\n", pad, left_local));
            out.push_str(&format!("{}        i32.const 4\n", pad));
            out.push_str(&format!("{}        i32.add\n", pad));
            out.push_str(&format!("{}        local.get {}\n", pad, idx_local));
            out.push_str(&format!("{}        i32.add\n", pad));
            out.push_str(&format!("{}        i32.load8_u\n", pad));
            out.push_str(&format!("{}        local.get {}\n", pad, right_local));
            out.push_str(&format!("{}        i32.const 4\n", pad));
            out.push_str(&format!("{}        i32.add\n", pad));
            out.push_str(&format!("{}        local.get {}\n", pad, idx_local));
            out.push_str(&format!("{}        i32.add\n", pad));
            out.push_str(&format!("{}        i32.load8_u\n", pad));
            out.push_str(&format!("{}        i32.ne\n", pad));
            out.push_str(&format!("{}        if\n", pad));
            out.push_str(&format!("{}          i32.const 0\n", pad)); // bytes differ
            out.push_str(&format!("{}          br 3 ;; exit with 0\n", pad));
            out.push_str(&format!("{}        end\n", pad));
            // Increment idx
            out.push_str(&format!("{}        local.get {}\n", pad, idx_local));
            out.push_str(&format!("{}        i32.const 1\n", pad));
            out.push_str(&format!("{}        i32.add\n", pad));
            out.push_str(&format!("{}        local.set {}\n", pad, idx_local));
            out.push_str(&format!("{}        br 0 ;; continue loop\n", pad));
            out.push_str(&format!("{}      end ;; loop\n", pad));
            out.push_str(&format!(
                "{}      i32.const 1 ;; fallback (empty strings)\n",
                pad
            ));
            out.push_str(&format!("{}    end ;; comparison result block\n", pad));
            out.push_str(&format!("{}  end ;; if\n", pad));
            out.push_str(&format!("{}end ;; string-eq outer\n", pad));
            if rc_on() {
                if !borrowed_left_local {
                    emit_drop_local(out, &pad, left_local, &Type::Str);
                }
                if !borrowed_right_local {
                    emit_drop_local(out, &pad, right_local, &Type::Str);
                }
            }
            Type::S32
        }
        // String: from-bytes - create string from list<u8>
        Expr::StringFromBytes { bytes } => {
            // Evaluate bytes list pointer
            let bytes_local = env.declare_local(Type::S32);
            let borrowed_bytes_local = rc_borrow_read(bytes, &[], &|n| env.is_borrowed(n));
            gen_expr(
                bytes, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, bytes_local));

            // Get length from list (list layout: { len, cap, data_ptr })
            let len_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, bytes_local));
            out.push_str(&format!("{}i32.load\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, len_local));

            // Allocate new string: 4 bytes for length + len bytes for data
            let new_ptr_local = env.declare_local(Type::S32);

            // size = 4 + len
            out.push_str(&format!("{}i32.const 4\n", pad));
            out.push_str(&format!("{}local.get {}\n", pad, len_local));
            out.push_str(&format!("{}i32.add\n", pad));
            out.push_str(&format!("{}call $__alloc\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, new_ptr_local));

            // Store length in new string
            out.push_str(&format!("{}local.get {}\n", pad, new_ptr_local));
            out.push_str(&format!("{}local.get {}\n", pad, len_local));
            out.push_str(&format!("{}i32.store\n", pad));

            // Copy each element into the string: a list<u8> keeps each byte in a 4-byte slot
            // (type_size(U8), as list-push and the CGRF codec do), a string one byte each.
            // The list's data is at its data_ptr (offset 8; 0 when empty, and len is 0 then)
            let i_local = env.declare_local(Type::S32);
            out.push_str(&format!(
                "{pad}i32.const 0\n{pad}local.set {i_local}\n{pad}block\n{pad}  loop\n{pad}    local.get {i_local}\n{pad}    local.get {len_local}\n{pad}    i32.ge_u\n{pad}    br_if 1\n{pad}    local.get {new_ptr_local}\n{pad}    local.get {i_local}\n{pad}    i32.add\n{pad}    local.get {bytes_local}\n{pad}    i32.load offset=8\n{pad}    local.get {i_local}\n{pad}    i32.const 4\n{pad}    i32.mul\n{pad}    i32.add\n{pad}    i32.load\n{pad}    i32.store8 offset=4\n{pad}    local.get {i_local}\n{pad}    i32.const 1\n{pad}    i32.add\n{pad}    local.set {i_local}\n{pad}    br 0\n{pad}  end\n{pad}end\n"
            ));

            // Return new string pointer
            out.push_str(&format!("{}local.get {}\n", pad, new_ptr_local));
            if rc_on() && !borrowed_bytes_local {
                emit_drop_local(out, &pad, bytes_local, &Type::List(Box::new(Type::U8)));
            }
            Type::Str
        }
        // String: to-bytes - convert string to list<u8>
        Expr::StringToBytes { string } => {
            // Evaluate string pointer
            let str_local = env.declare_local(Type::S32);
            let borrowed_str_local = rc_borrow_read(string, &[], &|n| env.is_borrowed(n));
            gen_expr(
                string, out, indent, env, signatures, globals, records, variants, false,
            );
            out.push_str(&format!("{}local.set {}\n", pad, str_local));

            // Get length from string (string layout: [4 bytes len][data])
            let len_local = env.declare_local(Type::S32);
            out.push_str(&format!("{}local.get {}\n", pad, str_local));
            out.push_str(&format!("{}i32.load\n", pad));
            out.push_str(&format!("{}local.set {}\n", pad, len_local));

            // A new list (layout { len, cap, data_ptr }, as list-new and push make it): its
            // data is a block of len bytes, or null when empty. (This wrote the old inline
            // [len][data] layout, so the list's cap and data_ptr were the string's bytes, and
            // whatever read it followed a garbage pointer.)
            let new_ptr_local = env.declare_local(Type::S32);
            let data_local = env.declare_local(Type::S32);
            // len * 4 wraps in i32 past 2^30 bytes, and the copy would then write past the
            // block (ivo): stop first. No string that long fits in a 32-bit memory anyway
            out.push_str(&format!(
                "{pad}local.get {len_local}\n{pad}i32.const 1073741823\n{pad}i32.gt_u\n{pad}if\n{pad}  unreachable\n{pad}end\n"
            ));
            out.push_str(&format!(
                "{pad}local.get {len_local}\n{pad}if (result i32)\n{pad}  local.get {len_local}\n{pad}  i32.const 4\n{pad}  i32.mul\n{pad}  call $__alloc\n{pad}else\n{pad}  i32.const 0\n{pad}end\n{pad}local.set {data_local}\n"
            ));
            emit_alloc_const(out, &pad, 12);
            out.push_str(&format!("{}local.set {}\n", pad, new_ptr_local));
            out.push_str(&format!(
                "{pad}local.get {new_ptr_local}\n{pad}local.get {len_local}\n{pad}i32.store\n{pad}local.get {new_ptr_local}\n{pad}local.get {len_local}\n{pad}i32.store offset=4\n{pad}local.get {new_ptr_local}\n{pad}local.get {data_local}\n{pad}i32.store offset=8\n"
            ));

            // Copy each byte of the string into its 4-byte slot (type_size(U8))
            let i_local = env.declare_local(Type::S32);
            out.push_str(&format!(
                "{pad}i32.const 0\n{pad}local.set {i_local}\n{pad}block\n{pad}  loop\n{pad}    local.get {i_local}\n{pad}    local.get {len_local}\n{pad}    i32.ge_u\n{pad}    br_if 1\n{pad}    local.get {data_local}\n{pad}    local.get {i_local}\n{pad}    i32.const 4\n{pad}    i32.mul\n{pad}    i32.add\n{pad}    local.get {str_local}\n{pad}    local.get {i_local}\n{pad}    i32.add\n{pad}    i32.load8_u offset=4\n{pad}    i32.store\n{pad}    local.get {i_local}\n{pad}    i32.const 1\n{pad}    i32.add\n{pad}    local.set {i_local}\n{pad}    br 0\n{pad}  end\n{pad}end\n"
            ));

            // Return new list pointer
            out.push_str(&format!("{}local.get {}\n", pad, new_ptr_local));
            if rc_on() && !borrowed_str_local {
                emit_drop_local(out, &pad, str_local, &Type::Str);
            }
            Type::List(Box::new(Type::U8))
        }
    }
}

pub(crate) struct CodegenEnv {
    bindings: Vec<(String, u32)>,
    param_count: u32,
    locals: Vec<Type>,
    param_types: Vec<Type>,
    /// RC: which parameters and locals hold borrowed references (rc.rs): their
    /// function never drops them, and every use that needs a reference dups it.
    borrowed: Vec<bool>,
}

impl CodegenEnv {
    fn new(params: &[Parameter]) -> Self {
        let mut bindings = Vec::new();
        for (idx, name) in params.iter().enumerate() {
            bindings.push((name.name.clone(), idx as u32));
        }
        Self {
            bindings,
            param_count: params.len() as u32,
            locals: Vec::new(),
            param_types: params.iter().map(|p| p.ty.clone()).collect(),
            borrowed: vec![false; params.len()],
        }
    }

    fn declare_local(&mut self, ty: Type) -> u32 {
        let idx = self.param_count + self.locals.len() as u32;
        self.locals.push(ty);
        self.borrowed.push(false);
        idx
    }

    /// RC: the binding in local `idx` holds a borrowed reference.
    fn mark_borrowed(&mut self, idx: u32) {
        self.borrowed[idx as usize] = true;
    }

    fn push_binding(&mut self, name: String, idx: u32) {
        self.bindings.push((name, idx));
    }

    fn pop_binding(&mut self) {
        self.bindings.pop();
    }

    /// Whether `name` (its innermost binding) holds a borrowed reference: a
    /// borrowed parameter, or a borrowed `let` or `match` binding.
    fn is_borrowed(&self, name: &str) -> bool {
        self.bindings
            .iter()
            .rev()
            .find(|(n, _)| n == name)
            .is_some_and(|(_, idx)| self.borrowed.get(*idx as usize).copied().unwrap_or(false))
    }

    /// The binding of `name`, if there is one.
    fn try_lookup(&self, name: &str) -> Option<(u32, Type)> {
        self.bindings
            .iter()
            .rev()
            .any(|(n, _)| n == name)
            .then(|| self.lookup(name))
    }

    fn lookup(&self, name: &str) -> (u32, Type) {
        let (_name, idx) = self
            .bindings
            .iter()
            .rev()
            .find(|(n, _)| n == name)
            .unwrap_or_else(|| panic!("Codegen missing variable {}", name));
        let ty = if (*idx as usize) < self.param_count as usize {
            self.param_types[*idx as usize].clone()
        } else {
            let local_idx = *idx as usize - self.param_count as usize;
            self.locals[local_idx].clone()
        };
        (*idx, ty)
    }
}

/// RC: for each of the alternative bodies of an `if` or a `match`, the bindings live
/// before the branch point that die at the start of that body, sorted.
fn rc_branch_drops(bodies: &[&Expr]) -> Vec<Vec<String>> {
    if !rc_on() {
        return vec![Vec::new(); bodies.len()];
    }
    let outer: Vec<HashSet<String>> = bodies.iter().map(|b| rc_live_outside(b)).collect();
    let all: HashSet<String> = outer.iter().flatten().cloned().collect();
    outer
        .iter()
        .map(|live| {
            let mut dead: Vec<String> = all.difference(live).cloned().collect();
            dead.sort();
            dead
        })
        .collect()
}

/// Load the value of type `ty` at `offset` in the object `ptr`.
fn emit_field_load(out: &mut String, pad: &str, ptr: u32, offset: usize, ty: &Type) {
    let load = match ty {
        Type::Int => contract_only(),
        Type::S64 | Type::U64 => "i64.load",
        Type::F32 => "f32.load",
        Type::F64 => "f64.load",
        // Smaller scalars are held as i32, resources are i32 handles, and the rest are
        // pointers.
        _ => "i32.load",
    };
    out.push_str(&format!(
        "{pad}local.get {ptr}\n{pad}{load} offset={offset}\n"
    ));
}

/// Where a name in a pattern finds its value: a local with an object's address, the offset
/// in the object, and the type there.
type Place = (u32, usize, Type);

/// Test the object `at` (a local with its address, and its type) against the pattern
/// `(name part ...)`, going to the label `next` if it doesn't match. The places of the
/// names it binds are added to `found`. Only reads, so no count changes.
#[allow(clippy::too_many_arguments)]
fn emit_pattern_test(
    out: &mut String,
    pad: &str,
    env: &mut CodegenEnv,
    name: &str,
    parts: &[MatchPattern],
    at: (u32, &Type),
    next: &str,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
    found: &mut Vec<Place>,
) {
    let (ptr, ty) = at;
    let shapes = shapes(ty, records, variants).expect("type checking already performed");
    let tag = shapes
        .iter()
        .position(|s| s.name == name)
        .expect("type checking already performed");
    if shapes.len() > 1 {
        out.push_str(&format!(
            "{pad}local.get {ptr}\n{pad}i32.load\n{pad}i32.const {tag}\n{pad}i32.ne\n{pad}br_if {next}\n"
        ));
    }
    // A record has no tag before its fields.
    let mut offset = if matches!(ty, Type::Record(_)) { 0 } else { 4 };
    for (part, (ty, _)) in parts.iter().zip(&shapes[tag].fields) {
        match part {
            MatchPattern::Name(_) => found.push((ptr, offset, ty.clone())),
            MatchPattern::Case { name, parts } => {
                emit_field_load(out, pad, ptr, offset, ty);
                let inner = env.declare_local(Type::S32);
                out.push_str(&format!("{pad}local.set {inner}\n"));
                let at = (inner, ty);
                emit_pattern_test(
                    out, pad, env, name, parts, at, next, records, variants, found,
                );
            }
        }
        offset += type_size(ty);
    }
}

/// RC: drop the counted bindings named `names`.
fn emit_drop_names(out: &mut String, pad: &str, env: &CodegenEnv, names: &[String]) {
    for n in names {
        if let Some((idx, ty)) = env.try_lookup(n)
            && is_counted(&ty)
            && !env.is_borrowed(n)
        {
            emit_drop_local(out, pad, idx, &ty);
        }
    }
}

/// RC: a match binding of a counted type that its arm uses takes its own
/// reference (the scrutinee is dropped after the bindings). The loaded value is on
/// the stack.
fn rc_dup_binding(out: &mut String, pad: &str, ty: &Type, body: &Expr, name: &str) {
    if rc_on() && is_counted(ty) && rc_live_in(body).contains(name) {
        emit_dup(out, &format!("{pad}    "));
    }
}

/// Copy the [len:u32][len bytes] object whose address is on the stack into a new
/// block; leaves the new address.
fn emit_copy_len_prefixed(out: &mut String, pad: &str, env: &mut CodegenEnv) {
    let src = env.declare_local(Type::S32);
    let dst = env.declare_local(Type::S32);
    out.push_str(&format!(
        "{pad}local.tee {src}\n{pad}i32.load\n{pad}i32.const 4\n{pad}i32.add\n{pad}call $__alloc\n{pad}local.tee {dst}\n\
         {pad}local.get {src}\n{pad}local.get {src}\n{pad}i32.load\n{pad}i32.const 4\n{pad}i32.add\n{pad}memory.copy\n{pad}local.get {dst}\n"
    ));
}

/// Mark the block whose payload address is on the stack as raw (debug RC builds:
/// the verifier skips raw blocks). The address stays on the stack.
fn emit_mark_raw(out: &mut String, pad: &str, env: &mut CodegenEnv) {
    let p = env.declare_local(Type::S32);
    out.push_str(&format!(
        "{pad}local.tee {p}\n{pad}i32.const 8\n{pad}i32.sub\n{pad}i32.const {RAW_RC}\n{pad}i32.store\n{pad}local.get {p}\n"
    ));
}

/// RC: a copy of the list in `list_local` with room for one more element, its
/// elements dupped; the original loses this reference (it has others, or this
/// would not be a copy). Returns the local holding the copy.
fn emit_list_copy(
    out: &mut String,
    pad: &str,
    env: &mut CodegenEnv,
    list_local: u32,
    elem_type: &Type,
) -> u32 {
    let elem_size = type_size(elem_type);
    let copy = env.declare_local(Type::S32);
    let data = env.declare_local(Type::S32);
    let i = env.declare_local(Type::S32);
    emit_alloc_const(out, pad, 12);
    out.push_str(&format!("{pad}local.set {copy}\n"));
    // data = alloc((len + 1) * elem_size); copy len elements into it
    out.push_str(&format!(
        "{pad}local.get {list_local}\n{pad}i32.load\n{pad}i32.const 1\n{pad}i32.add\n{pad}i32.const {elem_size}\n{pad}i32.mul\n{pad}call $__alloc\n{pad}local.set {data}\n"
    ));
    out.push_str(&format!(
        "{pad}local.get {data}\n{pad}local.get {list_local}\n{pad}i32.load offset=8\n{pad}local.get {list_local}\n{pad}i32.load\n{pad}i32.const {elem_size}\n{pad}i32.mul\n{pad}memory.copy\n"
    ));
    // header: len, cap = (block size - header) / elem_size, data
    out.push_str(&format!(
        "{pad}local.get {copy}\n{pad}local.get {list_local}\n{pad}i32.load\n{pad}i32.store\n\
         {pad}local.get {copy}\n{pad}local.get {data}\n{pad}i32.const {sz_off}\n{pad}i32.sub\n{pad}i32.load\n{pad}i32.const {BLOCK_HEADER}\n{pad}i32.sub\n{pad}i32.const {elem_size}\n{pad}i32.div_u\n{pad}i32.store offset=4\n\
         {pad}local.get {copy}\n{pad}local.get {data}\n{pad}i32.store offset=8\n",
        sz_off = BLOCK_HEADER - 4,
    ));
    // the copy holds a second reference to every element
    if is_counted(elem_type) {
        out.push_str(&format!(
            "{pad}i32.const 0\n{pad}local.set {i}\n{pad}block\n{pad}  loop\n\
             {pad}    local.get {i}\n{pad}    local.get {list_local}\n{pad}    i32.load\n{pad}    i32.ge_u\n{pad}    br_if 1\n\
             {pad}    local.get {data}\n{pad}    local.get {i}\n{pad}    i32.const {elem_size}\n{pad}    i32.mul\n{pad}    i32.add\n{pad}    i32.load\n{pad}    call $__dup\n{pad}    drop\n\
             {pad}    local.get {i}\n{pad}    i32.const 1\n{pad}    i32.add\n{pad}    local.set {i}\n{pad}    br 0\n{pad}  end\n{pad}end\n"
        ));
    }
    // the original keeps its other references
    out.push_str(&format!(
        "{pad}local.get {list_local}\n{pad}i32.const 8\n{pad}i32.sub\n{pad}local.get {list_local}\n{pad}i32.const 8\n{pad}i32.sub\n{pad}i32.load\n{pad}i32.const 1\n{pad}i32.sub\n{pad}i32.store\n"
    ));
    copy
}

/// RC, end of an export wrapper: the result is encoded, so drop it; in debug
/// builds mark the output buffer raw and verify the heap (§5.5).
fn rc_export_finish(out: &mut String, return_type: &Type) {
    if !rc_on() {
        return;
    }
    if is_counted(return_type) {
        out.push_str("    local.get $value\n");
        emit_drop(out, "    ", return_type);
    }
    if rc_debug() {
        out.push_str(&format!(
            "    local.get $out_ptr\n    i32.const 8\n    i32.sub\n    i32.const {RAW_RC}\n    i32.store\n    call $__heap_verify\n    drop\n"
        ));
    }
}

pub(crate) fn expr_type(
    expr: &Expr,
    env: &CodegenEnv,
    signatures: &HashMap<String, Signature>,
    globals: &HashMap<String, (Type, bool)>,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
) -> Type {
    let mut vars = HashMap::new();
    for (name, idx) in &env.bindings {
        let ty = if (*idx as usize) < env.param_count as usize {
            env.param_types[*idx as usize].clone()
        } else {
            let local_idx = *idx as usize - env.param_count as usize;
            env.locals[local_idx].clone()
        };
        vars.insert(name.clone(), ty);
    }
    check_expr(expr, &vars, signatures, globals, records, variants)
        .expect("type checking already performed")
}

/// Classify an integer-family scalar for conversion:
/// `(backed_by_i64, source_is_signed, narrowing_mask)`.
///
/// `narrowing_mask` is `Some` for refinements narrower than their i32 backing
/// (u8/u16); after a wrap or extend lands a value in an i32, the mask clamps it
/// to the type's range. `source_is_signed` decides sign- vs zero-extension when
/// widening to i64. `bool` is i32-backed and handled separately (0/1 coercion).
pub(crate) fn int_kind(ty: &Type) -> Option<(bool, bool, Option<&'static str>)> {
    match ty {
        Type::S32 => Some((false, true, None)),
        Type::U32 => Some((false, false, None)),
        Type::U16 => Some((false, false, Some("i32.const 65535"))),
        Type::U8 => Some((false, false, Some("i32.const 255"))),
        Type::Bool => Some((false, false, None)),
        Type::S64 => Some((true, true, None)),
        Type::U64 => Some((true, false, None)),
        _ => None,
    }
}

/// The WASM instruction sequence that converts a value of `from` into `to`.
/// `Some(vec![])` means the conversion is a no-op (same representation);
/// `None` means there is no supported conversion.
pub(crate) fn conversion_instr(from: &Type, to: &Type) -> Option<Vec<&'static str>> {
    use Type::*;
    if from == to {
        return Some(vec![]);
    }
    // Float <-> float.
    match (from, to) {
        (F32, F64) => return Some(vec!["f64.promote_f32"]),
        (F64, F32) => return Some(vec!["f32.demote_f64"]),
        _ => {}
    }
    let from_int = int_kind(from);
    // Casting to bool is a zero-test against the source's own width, so it must
    // come before any wrap that would discard high bits.
    if matches!(to, Bool) {
        if let Some((from64, _, _)) = from_int {
            return Some(if from64 {
                vec!["i64.const 0", "i64.ne"]
            } else {
                vec!["i32.const 0", "i32.ne"]
            });
        }
        return match from {
            F32 => Some(vec!["f32.const 0", "f32.ne"]),
            F64 => Some(vec!["f64.const 0", "f64.ne"]),
            _ => None,
        };
    }
    let to_int = int_kind(to);
    // Integer family -> integer family: adjust backing width, then clamp range.
    if let (Some((from64, from_signed, _)), Some((to64, _, to_mask))) = (from_int, to_int) {
        let mut instrs = Vec::new();
        if from64 && !to64 {
            instrs.push("i32.wrap_i64");
        } else if !from64 && to64 {
            instrs.push(if from_signed {
                "i64.extend_i32_s"
            } else {
                "i64.extend_i32_u"
            });
        }
        if let Some(mask) = to_mask {
            instrs.push(mask);
            instrs.push("i32.and");
        }
        return Some(instrs);
    }
    // Integer -> float.
    if let Some((from64, from_signed, _)) = from_int {
        return match (from64, from_signed, to) {
            (false, true, F32) => Some(vec!["f32.convert_i32_s"]),
            (false, true, F64) => Some(vec!["f64.convert_i32_s"]),
            (false, false, F32) => Some(vec!["f32.convert_i32_u"]),
            (false, false, F64) => Some(vec!["f64.convert_i32_u"]),
            (true, true, F32) => Some(vec!["f32.convert_i64_s"]),
            (true, true, F64) => Some(vec!["f64.convert_i64_s"]),
            (true, false, F32) => Some(vec!["f32.convert_i64_u"]),
            (true, false, F64) => Some(vec!["f64.convert_i64_u"]),
            _ => None,
        };
    }
    // Float -> integer: truncate to the target width/signedness, then clamp.
    if let Some((to64, to_signed, to_mask)) = to_int {
        let mut instrs = Vec::new();
        match (from, to64, to_signed) {
            (F32, false, true) => instrs.push("i32.trunc_f32_s"),
            (F64, false, true) => instrs.push("i32.trunc_f64_s"),
            (F32, false, false) => instrs.push("i32.trunc_f32_u"),
            (F64, false, false) => instrs.push("i32.trunc_f64_u"),
            (F32, true, true) => instrs.push("i64.trunc_f32_s"),
            (F64, true, true) => instrs.push("i64.trunc_f64_s"),
            (F32, true, false) => instrs.push("i64.trunc_f32_u"),
            (F64, true, false) => instrs.push("i64.trunc_f64_u"),
            _ => return None,
        }
        if let Some(mask) = to_mask {
            instrs.push(mask);
            instrs.push("i32.and");
        }
        return Some(instrs);
    }
    None
}

/// Check if a type is unit (empty tuple)
pub(crate) fn is_unit_type(ty: &Type) -> bool {
    matches!(ty, Type::Tuple(elems) if elems.is_empty())
}

pub(crate) fn wat_type(ty: &Type) -> &'static str {
    match ty {
        Type::Int => contract_only(),
        Type::S32 => "i32",
        Type::S64 => "i64",
        Type::F32 => "f32",
        Type::F64 => "f64",
        Type::U8 => "i32",
        Type::Bool => "i32",
        Type::U16 => "i32",
        Type::U32 => "i32",
        Type::U64 => "i64",
        // All compound types are pointer-sized (i32 handles)
        Type::Record(_)
        | Type::Variant(_)
        | Type::Option(_)
        | Type::Result(_, _)
        | Type::List(_)
        | Type::Str
        | Type::Tuple(_)
        // Dynamic value is a pointer to a self-contained CGRF blob
        | Type::Any => "i32",
        // Resources are i32 handles
        Type::Resource(_) | Type::Borrow(_) => "i32",
    }
}

/// Emit the (result ...) clause for a function or a block, or nothing if unit type
pub(crate) fn emit_wat_result(ty: &Type) -> String {
    if is_unit_type(ty) {
        String::new()
    } else {
        format!("(result {})", wat_type(ty))
    }
}

/// Convert a Type to Pact syntax string.
pub(crate) fn pact_type(ty: &Type) -> String {
    match ty {
        Type::Int => contract_only(),
        Type::S32 => "s32".to_string(),
        Type::S64 => "s64".to_string(),
        Type::F32 => "f32".to_string(),
        Type::F64 => "f64".to_string(),
        Type::U8 => "u8".to_string(),
        Type::Bool => "bool".to_string(),
        Type::U16 => "u16".to_string(),
        Type::U32 => "u32".to_string(),
        Type::U64 => "u64".to_string(),
        Type::Record(name) | Type::Variant(name) => name.clone(),
        Type::Option(inner) => format!("option<{}>", pact_type(inner)),
        Type::Result(ok, err) => format!("result<{}, {}>", pact_type(ok), pact_type(err)),
        Type::List(inner) => format!("list<{}>", pact_type(inner)),
        Type::Str => "string".to_string(),
        Type::Any => "value".to_string(),
        Type::Resource(name) => name.clone(),
        Type::Borrow(inner) => format!("borrow<{}>", pact_type(inner)),
        Type::Tuple(elems) => {
            let inner: Vec<String> = elems.iter().map(pact_type).collect();
            format!("tuple<{}>", inner.join(", "))
        }
    }
}

/// Generate a Pact interface definition from the program.
///
/// Pact is Theater's interface definition language, replacing WIT.
/// Unlike WIT's package/world structure, Pact uses a simpler interface model.
pub fn generate_pact(prog: &Program, default_name: &str) -> String {
    let mut out = String::new();

    // Use world config name if available, otherwise use provided default (source file name)
    let interface_name = if let Some(world_config) = &prog.world_config {
        world_config.name.as_str()
    } else {
        default_name
    };

    out.push_str(&format!("interface {} {{\n", interface_name));

    // Generate record type declarations
    for record in &prog.records {
        out.push_str(&format!("    record {} {{\n", record.name));
        for field in &record.fields {
            out.push_str(&format!(
                "        {}: {},\n",
                field.name,
                pact_type(&field.ty)
            ));
        }
        out.push_str("    }\n\n");
    }

    // Generate variant type declarations
    for variant in &prog.variants {
        out.push_str(&format!("    variant {} {{\n", variant.name));
        for case in &variant.cases {
            if case.payload.is_empty() {
                out.push_str(&format!("        {},\n", case.name));
            } else if case.payload.len() == 1 {
                out.push_str(&format!(
                    "        {}({}),\n",
                    case.name,
                    pact_type(&case.payload[0])
                ));
            } else {
                let types: Vec<String> = case.payload.iter().map(pact_type).collect();
                out.push_str(&format!(
                    "        {}(tuple<{}>),\n",
                    case.name,
                    types.join(", ")
                ));
            }
        }
        out.push_str("    }\n\n");
    }

    // Generate imports block
    let has_imports = if let Some(world_config) = &prog.world_config {
        !world_config.external_imports.is_empty()
    } else {
        !prog.imports.is_empty()
    };

    if has_imports {
        out.push_str("    imports {\n");

        if let Some(world_config) = &prog.world_config {
            // External imports (e.g., theater:simple/runtime)
            for ext_import in &world_config.external_imports {
                out.push_str(&format!("        {}\n", ext_import.to_wit_ref()));
            }
        } else {
            // Group imports by module
            let mut imports_by_module: BTreeMap<&str, Vec<&Import>> = BTreeMap::new();
            for import in &prog.imports {
                imports_by_module
                    .entry(import.module.as_str())
                    .or_default()
                    .push(import);
            }
            for (module, _imports) in imports_by_module {
                out.push_str(&format!("        {}\n", module));
            }
        }

        out.push_str("    }\n\n");
    }

    // Generate exports block
    let has_exports = if let Some(world_config) = &prog.world_config {
        !world_config.external_exports.is_empty() || !prog.exports.is_empty()
    } else {
        !prog.exports.is_empty()
    };

    if has_exports {
        out.push_str("    exports {\n");

        // External exports (interface implementations)
        if let Some(world_config) = &prog.world_config {
            for ext_export in &world_config.external_exports {
                out.push_str(&format!("        {}\n", ext_export.to_wit_ref()));
            }
        }

        // Local function exports
        for export in &prog.exports {
            let func = find_function(prog, &export.func_name);
            out.push_str(&format!("        {}: func(", export.export_name));
            for (i, param) in func.params.iter().enumerate() {
                if i > 0 {
                    out.push_str(", ");
                }
                out.push_str(&format!("{}: {}", param.name, pact_type(&param.ty)));
            }
            out.push_str(&format!(") -> {}\n", pact_type(&func.return_type)));
        }

        out.push_str("    }\n");
    }

    out.push_str("}\n");

    out
}

pub(crate) fn find_function<'a>(prog: &'a Program, name: &str) -> &'a Function {
    prog.functions
        .iter()
        .find(|f| f.name == name)
        .unwrap_or_else(|| panic!("Function '{}' not found during codegen", name))
}

// ============================================================================
// REPL Compilation Support
// ============================================================================

/// Transform an SExpr by inlining variable bindings as literal values
pub(crate) fn inline_bindings(sexpr: &SExpr, bindings: &HashMap<String, InlineValue>) -> SExpr {
    match sexpr {
        SExpr::Sym(name, span) => {
            if let Some(value) = bindings.get(name) {
                value_to_sexpr(value, span)
            } else {
                sexpr.clone()
            }
        }
        SExpr::List(items, span) => {
            let inlined_items: Vec<SExpr> = items
                .iter()
                .map(|item| inline_bindings(item, bindings))
                .collect();
            SExpr::List(inlined_items, span.clone())
        }
        SExpr::Quasiquote(inner, span) => {
            SExpr::Quasiquote(Box::new(inline_bindings(inner, bindings)), span.clone())
        }
        SExpr::Unquote(inner, span) => {
            SExpr::Unquote(Box::new(inline_bindings(inner, bindings)), span.clone())
        }
        SExpr::UnquoteSplice(inner, span) => {
            SExpr::UnquoteSplice(Box::new(inline_bindings(inner, bindings)), span.clone())
        }
        // Literals don't need inlining
        SExpr::Int { .. } | SExpr::Float { .. } | SExpr::Str(..) => sexpr.clone(),
        // Syntax forms - recurse into them
        SExpr::SyntaxQuote(inner, span) => {
            SExpr::SyntaxQuote(Box::new(inline_bindings(inner, bindings)), span.clone())
        }
        SExpr::Quasisyntax(inner, span) => {
            SExpr::Quasisyntax(Box::new(inline_bindings(inner, bindings)), span.clone())
        }
        SExpr::Unsyntax(inner, span) => {
            SExpr::Unsyntax(Box::new(inline_bindings(inner, bindings)), span.clone())
        }
        SExpr::UnsyntaxSplice(inner, span) => {
            SExpr::UnsyntaxSplice(Box::new(inline_bindings(inner, bindings)), span.clone())
        }
    }
}

/// Convert an InlineValue to an SExpr literal
pub(crate) fn value_to_sexpr(value: &InlineValue, span: &Span) -> SExpr {
    match value {
        InlineValue::S32(n) => SExpr::Int {
            value: *n as i64,
            ty: Type::S32,
            span: span.clone(),
        },
        InlineValue::S64(n) => SExpr::Int {
            value: *n,
            ty: Type::S64,
            span: span.clone(),
        },
        InlineValue::Int { value, ty } => SExpr::Int {
            value: *value,
            ty: ty.clone(),
            span: span.clone(),
        },
        InlineValue::F32(n) => SExpr::Float {
            value: *n as f64,
            ty: Type::F32,
            span: span.clone(),
        },
        InlineValue::F64(n) => SExpr::Float {
            value: *n,
            ty: Type::F64,
            span: span.clone(),
        },
        InlineValue::Str(s) => SExpr::Str(s.clone(), span.clone()),
        // Compound types need constructor calls - for now, panic with a clear message
        InlineValue::List { .. } => {
            panic!("TODO: inline list values as constructor calls")
        }
        InlineValue::Option { .. } => {
            panic!("TODO: inline option values as constructor calls")
        }
        InlineValue::Result { .. } => {
            panic!("TODO: inline result values as constructor calls")
        }
        InlineValue::Record { .. } => {
            panic!("TODO: inline record values as constructor calls")
        }
        InlineValue::Variant { .. } => {
            panic!("TODO: inline variant values as constructor calls")
        }
    }
}

// ============================================================================
// Pack Package Generation
// ============================================================================

/// CGRF format constants
const CGRF_MAGIC: u32 = 0x46524743; // "CGRF" in little-endian
const CGRF_VERSION: u16 = 3;

/// CGRF node kinds (also used as type tags for v2 encoding)
const CGRF_BOOL: u8 = 0x01;
const CGRF_S32: u8 = 0x02;
const CGRF_S64: u8 = 0x03;
const CGRF_F32: u8 = 0x04;
const CGRF_F64: u8 = 0x05;
const CGRF_STRING: u8 = 0x06;
const CGRF_LIST: u8 = 0x07;
const CGRF_VARIANT: u8 = 0x08;
const CGRF_RECORD: u8 = 0x09;
const CGRF_OPTION: u8 = 0x0A;
const CGRF_TUPLE: u8 = 0x0B;
const CGRF_U8: u8 = 0x0C;
const CGRF_U16: u8 = 0x0D;
const CGRF_U32: u8 = 0x0E;
const CGRF_U64: u8 = 0x0F;
const CGRF_RESULT: u8 = 0x14;
const CGRF_ARRAY: u8 = 0x15;

/// Static data (the Pack metadata, then string literals) starts here: past the
/// encoder stack (0xB000-0xBFFF) and past the end of the host's scratch buffer
/// (0x4008 + 32 KiB = 0xC008). The heap (`$__heap_base`) starts after the static
/// data. (The metadata used to sit at a fixed 0xA000 with 8 KiB reserved; a large
/// interface ran over the encoder stack, the literals, and the heap.)
const STATIC_DATA_OFFSET: u32 = 0xC010;

/// Static data: the Pack metadata, and string literals, one `[len:u32][utf-8 bytes]`
/// object per distinct literal (the same layout as a heap string). Nothing writes into
/// a string, so every evaluation of a literal shares the one copy.
#[derive(Default)]
struct StaticStrings {
    bytes: Vec<u8>,
    addrs: HashMap<String, u32>,
}

impl StaticStrings {
    /// Place raw bytes (4-aligned) in static data; returns their address.
    fn place(&mut self, bytes: &[u8]) -> u32 {
        while !self.bytes.len().is_multiple_of(4) {
            self.bytes.push(0);
        }
        let addr = STATIC_DATA_OFFSET + self.bytes.len() as u32;
        self.bytes.extend_from_slice(bytes);
        addr
    }

    fn intern(&mut self, s: &str) -> u32 {
        if let Some(&addr) = self.addrs.get(s) {
            return addr;
        }
        while !self.bytes.len().is_multiple_of(4) {
            self.bytes.push(0);
        }
        let addr = STATIC_DATA_OFFSET + self.bytes.len() as u32;
        self.bytes
            .extend_from_slice(&(s.len() as u32).to_le_bytes());
        self.bytes.extend_from_slice(s.as_bytes());
        self.addrs.insert(s.to_string(), addr);
        addr
    }

    /// First heap address: the end of static data, 16-byte aligned.
    fn heap_base(&self) -> u32 {
        (STATIC_DATA_OFFSET + self.bytes.len() as u32 + 15) & !15
    }
}

thread_local! {
    /// Set while `generate_wat_pack` runs (the only code generator).
    static STATIC_STRINGS: std::cell::RefCell<Option<StaticStrings>> =
        const { std::cell::RefCell::new(None) };
}

thread_local! {
    /// The program's records while `generate_wat_pack` runs, for the CGRF
    /// encoder (a record's fields and their types).
    static ENC_RECORDS: std::cell::RefCell<HashMap<String, RecordDef>> =
        std::cell::RefCell::new(HashMap::new());
}

/// Installs the records for the encoder, and clears them when dropped.
struct EncRecordsScope;

impl EncRecordsScope {
    fn enter(records: &HashMap<String, RecordDef>) -> Self {
        ENC_RECORDS.with(|t| *t.borrow_mut() = records.clone());
        EncRecordsScope
    }
}

impl Drop for EncRecordsScope {
    fn drop(&mut self) {
        ENC_RECORDS.with(|t| t.borrow_mut().clear());
    }
}

/// The static address of literal `s`.
fn intern_static_string(s: &str) -> u32 {
    STATIC_STRINGS.with(|t| {
        t.borrow_mut()
            .as_mut()
            .expect("string literals are interned while generate_wat_pack runs")
            .intern(s)
    })
}

/// Installs an empty literal table for `generate_wat_pack`, and clears it when that
/// returns (or unwinds).
struct StaticStringsScope;

impl StaticStringsScope {
    fn enter() -> Self {
        STATIC_STRINGS.with(|t| *t.borrow_mut() = Some(StaticStrings::default()));
        StaticStringsScope
    }
}

impl Drop for StaticStringsScope {
    fn drop(&mut self) {
        STATIC_STRINGS.with(|t| *t.borrow_mut() = None);
    }
}

/// Get the type tag byte for a type (for CGRF v2 encoding)
pub(crate) fn type_to_tag(ty: &Type) -> u8 {
    match ty {
        Type::Int => contract_only(),
        Type::S32 => CGRF_S32,
        Type::S64 => CGRF_S64,
        Type::F32 => CGRF_F32,
        Type::F64 => CGRF_F64,
        Type::U8 => CGRF_U8,
        Type::Bool => CGRF_BOOL,
        Type::U16 => CGRF_U16,
        Type::U32 => CGRF_U32,
        Type::U64 => CGRF_U64,
        Type::Str => CGRF_STRING,
        Type::List(_) => CGRF_LIST,
        Type::Option(_) => CGRF_OPTION,
        Type::Result(_, _) => CGRF_RESULT,
        Type::Tuple(_) => CGRF_TUPLE,
        Type::Record(_) => CGRF_RECORD,
        Type::Variant(_) => CGRF_VARIANT,
        Type::Resource(_) => CGRF_RECORD, // Resources are treated as records for now
        Type::Borrow(inner) => type_to_tag(inner), // Borrow uses inner type's tag
        // Dynamic value has no single node kind; nesting `any` inside an
        // aggregate's v2 type tag is deferred (scalar slice uses top-level any).
        Type::Any => CGRF_VARIANT,
    }
}

/// Calculate the byte size of a type tag (for CGRF v2 encoding)
/// Simple types are 1 byte, compound types include nested type info
pub(crate) fn type_tag_size(ty: &Type) -> usize {
    match ty {
        Type::Int => contract_only(),
        Type::S32
        | Type::S64
        | Type::F32
        | Type::F64
        | Type::Str
        | Type::U8
        | Type::Bool
        | Type::U16
        | Type::U32
        | Type::U64 => 1,
        Type::List(inner) => 1 + type_tag_size(inner),
        Type::Option(inner) => 1 + type_tag_size(inner),
        Type::Result(ok, err) => 1 + type_tag_size(ok) + type_tag_size(err),
        Type::Tuple(elems) => 1 + 4 + elems.iter().map(type_tag_size).sum::<usize>(),
        Type::Record(name) | Type::Variant(name) | Type::Resource(name) => 1 + 4 + name.len(),
        Type::Borrow(inner) => type_tag_size(inner),
        Type::Any => 1,
    }
}

/// Convert Wisp Type to Pack Type for metadata encoding
pub(crate) fn wisp_type_to_pack_type(ty: &Type) -> pack::types::Type {
    match ty {
        Type::Int => contract_only(),
        Type::U8 => pack::types::Type::U8,
        Type::Bool => pack::types::Type::Bool,
        Type::U16 => pack::types::Type::U16,
        Type::U32 => pack::types::Type::U32,
        Type::U64 => pack::types::Type::U64,
        Type::S32 => pack::types::Type::S32,
        Type::S64 => pack::types::Type::S64,
        Type::F32 => pack::types::Type::F32,
        Type::F64 => pack::types::Type::F64,
        Type::Str => pack::types::Type::String,
        Type::List(inner) => pack::types::Type::List(Box::new(wisp_type_to_pack_type(inner))),
        Type::Option(inner) => pack::types::Type::Option(Box::new(wisp_type_to_pack_type(inner))),
        Type::Result(ok, err) => {
            // Pack's pact parser maps result<_, E> to Result { ok: Bool, err: E }
            // For compatibility, we convert unit (empty tuple) ok type to Bool
            let ok_type = if is_unit_type(ok) {
                pack::types::Type::Bool
            } else {
                wisp_type_to_pack_type(ok)
            };
            pack::types::Type::Result {
                ok: Box::new(ok_type),
                err: Box::new(wisp_type_to_pack_type(err)),
            }
        }
        Type::Tuple(elems) => {
            pack::types::Type::Tuple(elems.iter().map(wisp_type_to_pack_type).collect())
        }
        Type::Record(name) => pack::types::Type::Ref(pack::types::TypePath::simple(name.clone())),
        Type::Variant(name) => pack::types::Type::Ref(pack::types::TypePath::simple(name.clone())),
        Type::Resource(name) => pack::types::Type::Ref(pack::types::TypePath::simple(name.clone())),
        Type::Borrow(inner) => wisp_type_to_pack_type(inner),
        Type::Any => pack::types::Type::Value,
    }
}

/// Build the Pack `TypeDef`s for a Program's records and variants.
///
/// These are registered on each interface arena so that named references in
/// import/export signatures (`Type::Ref("runtime-error")`, `actor-info`, ...)
/// resolve *structurally* when Pack computes interface hashes — making a Wisp
/// declaration of a foreign type hash-identical to the type declared in the
/// peer's pact. Pack hashes a variant/record by its (sorted) field/case names
/// and child hashes, and does not hash the typedef set itself, so registering
/// extra, unreferenced typedefs is harmless; only referenced ones affect a hash.
pub(crate) fn program_pack_typedefs(prog: &Program) -> Vec<pack::types::TypeDef> {
    use pack::types::{Case, Field, Type as PackType, TypeDef};
    let mut defs = Vec::new();
    for rec in &prog.records {
        defs.push(TypeDef::record(
            rec.name.clone(),
            rec.fields
                .iter()
                .map(|f| Field::new(f.name.clone(), wisp_type_to_pack_type(&f.ty)))
                .collect(),
        ));
    }
    for var in &prog.variants {
        defs.push(TypeDef::variant(
            var.name.clone(),
            var.cases
                .iter()
                .map(|c| match c.payload.as_slice() {
                    [] => Case::unit(c.name.clone()),
                    [one] => Case::new(c.name.clone(), wisp_type_to_pack_type(one)),
                    many => Case::new(
                        c.name.clone(),
                        PackType::tuple(many.iter().map(wisp_type_to_pack_type).collect()),
                    ),
                })
                .collect(),
        ));
    }
    defs
}

/// Encode PackageMetadata for a Program to CGRF bytes with interface hashes.
///
/// This builds a Pack Arena from the Program and uses Pack's encode_metadata_with_hashes
/// to generate CGRF bytes that include Merkle-tree interface hashes for O(1) compatibility
/// checking at runtime.
pub(crate) fn encode_pack_metadata(prog: &Program) -> Vec<u8> {
    use pack::types::{Arena, Function, Param};
    // BTreeMap, not HashMap: we iterate these maps to emit interface arenas into the
    // metadata, so their order ends up in the embedded CGRF bytes. HashMap iteration
    // order is nondeterministic, which made the compiled wasm (and its WAT) differ
    // byte-for-byte between otherwise-identical builds. Sorting by interface name
    // gives a canonical, reproducible order; per-interface hashes don't depend on it.
    use std::collections::BTreeMap;

    // Named-type definitions, registered on every interface arena so that refs in
    // signatures resolve structurally during hashing (see program_pack_typedefs).
    let typedefs = program_pack_typedefs(prog);

    let mut package = Arena::new("package");

    // Build imports section - group by interface (module) name
    let mut imports_section = Arena::new("imports");
    let mut import_by_interface: BTreeMap<String, Vec<Function>> = BTreeMap::new();

    for imp in &prog.imports {
        // For unit return type, use empty results vec (not vec![Type::Tuple(vec![])])
        let results = if is_unit_type(&imp.return_type) {
            vec![]
        } else {
            vec![wisp_type_to_pack_type(&imp.return_type)]
        };
        let func = Function::with_signature(
            imp.name.clone(),
            imp.params
                .iter()
                .map(|p| Param::new(p.name.clone(), wisp_type_to_pack_type(&p.ty)))
                .collect(),
            results,
        );
        import_by_interface
            .entry(imp.module.clone())
            .or_default()
            .push(func);
    }

    for (interface_name, funcs) in import_by_interface {
        let mut interface_arena = Arena::new(interface_name);
        for td in &typedefs {
            interface_arena.add_type(td.clone());
        }
        for func in funcs {
            interface_arena.add_function(func);
        }
        imports_section.add_child(interface_arena);
    }

    package.add_child(imports_section);

    // Build exports section - group by interface name
    let mut exports_section = Arena::new("exports");
    let mut export_by_interface: BTreeMap<String, Vec<Function>> = BTreeMap::new();

    for exp in &prog.exports {
        if let Some(func) = prog.functions.iter().find(|f| f.name == exp.func_name) {
            // For unit return type, use empty results vec
            let results = if is_unit_type(&func.return_type) {
                vec![]
            } else {
                vec![wisp_type_to_pack_type(&func.return_type)]
            };
            // Split an interface-qualified export ("pkg:ns/iface.func") into its
            // interface ("pkg:ns/iface") and bare function name ("func"), and group
            // by that interface. This is what packr's arena stores and what
            // `has_export(interface, fn)` / rpc.describe read; putting everything
            // flat under a single "exports" interface made has_export always false
            // (so e.g. lifecycle delivery, gated on has_export, silently dropped).
            // Bare exports (no interface) stay under "exports".
            let (interface_name, fn_name) = match exp.export_name.rsplit_once('.') {
                Some((iface, name)) if iface.contains('/') => (iface.to_string(), name.to_string()),
                _ => ("exports".to_string(), exp.export_name.clone()),
            };
            let pack_func = Function::with_signature(
                fn_name,
                func.params
                    .iter()
                    .map(|p| Param::new(p.name.clone(), wisp_type_to_pack_type(&p.ty)))
                    .collect(),
                results,
            );
            export_by_interface
                .entry(interface_name)
                .or_default()
                .push(pack_func);
        }
    }

    for (interface_name, funcs) in export_by_interface {
        let mut interface_arena = Arena::new(interface_name);
        for td in &typedefs {
            interface_arena.add_type(td.clone());
        }
        for func in funcs {
            interface_arena.add_function(func);
        }
        exports_section.add_child(interface_arena);
    }

    package.add_child(exports_section);

    // Use Pack's encoder which includes interface hashes
    pack::metadata::encode_metadata_with_hashes(&package)
        .expect("Failed to encode pack metadata with hashes")
}

/// Generate WAT for a Pack-compatible package.
///
/// This produces WASM with:
/// - Export functions using Pack/Graph ABI calling convention: (i32, i32, i32, i32) -> i32
/// - CGRF encoding for input/output values
/// - Memory layout with input buffer at 0x0, output at 0x4000
///
/// `emit.debug_heap` (or `GRANITE_DEBUG_HEAP=1`) builds the debug heap: see
/// `emit_heap_runtime`. `emit.rc` (overridden by `GRANITE_RC`) counts
/// references: see `rc.rs`.
pub(crate) fn generate_wat_pack(
    prog: &Program,
    signatures: &HashMap<String, Signature>,
    emit: &EmitOptions,
) -> String {
    generate_wat_pack_denying(prog, signatures, emit, &[])
}

/// The answer a denied import's raw stub gives (0305): `()` for a unit return, and
/// otherwise `err("<iface> is not granted to this package")`. Wisp reaches every host
/// import a package may lack through raw-invoke, which hands this CGRF to `unmarshal`,
/// so whatever the declared type, a call is an ordinary `(err ...)` in Wisp. A typed
/// call is different: its wrapper would decode this as the declared type, so for a
/// return other than result, any or unit the wrapper traps instead
/// ([`generate_trap_wrapper`]). A stub never invents a value (lux).
pub(crate) fn denied_import_answer(import: &Import) -> Result<Vec<u8>, String> {
    use pack::abi::{Value, ValueType};
    let value = if is_unit_type(&import.return_type) {
        Value::Tuple(vec![])
    } else {
        Value::Result {
            ok_type: ValueType::Bool,
            err_type: ValueType::String,
            value: Err(Box::new(Value::String(format!(
                "{} is not granted to this package",
                import.module
            )))),
        }
    };
    pack::encode(&value).map_err(|e| {
        format!(
            "encoding the stub answer for {}.{}: {e:?}",
            import.module, import.name
        )
    })
}

/// Can a typed call to a denied import decode its stub's answer? Only for a result,
/// any or unit return; anything else gets a trapping wrapper.
fn denied_answer_decodes(import: &Import) -> bool {
    is_unit_type(&import.return_type)
        || matches!(import.return_type, Type::Any | Type::Result(_, _))
}

/// The typed wrapper for an import that has no working one: a denied import whose
/// return type its stub can't answer, or one whose types have no codec (the checker
/// refuses a typed call to that; `raw-invoke` doesn't use the wrapper). A call traps,
/// which stops the actor, rather than decode a value of the wrong type.
fn generate_trap_wrapper(out: &mut String, import: &Import, why: &str) {
    out.push_str(&format!("  (func ${} ", import.name));
    for param in &import.params {
        out.push_str(&format!("(param ${} {}) ", param.name, wat_type(&param.ty)));
    }
    out.push_str(&format!(
        "{}\n    ;; {}.{} {why}\n    unreachable)\n",
        emit_wat_result(&import.return_type),
        import.module,
        import.name
    ));
}

/// [`generate_wat_pack`] with `denied` imports left out of the module (0305): no wasm
/// import and no metadata entry for them, so the package imports only what it is granted.
/// Each gets a local stub under its raw symbol that answers [`denied_import_answer`], so
/// a call reaches Wisp as an ordinary `(err ...)`. Their typed wrappers stay, since code
/// calls some by name.
pub(crate) fn generate_wat_pack_denying(
    prog: &Program,
    signatures: &HashMap<String, Signature>,
    emit: &EmitOptions,
    denied: &[(Import, Vec<u8>)],
) -> String {
    let debug_heap = emit.debug_heap || debug_heap_from_env();
    let rc = rc_from_env().unwrap_or(emit.rc);
    let _rc = rc.then(|| RcModuleScope::enter(debug_heap));
    rc_infer_borrowed(&prog.functions);
    let _static_strings = StaticStringsScope::enter();
    FAILURES.take();
    let mut out = String::new();
    out.push_str("(module\n");

    // Generate import declarations with Pack/Graph ABI signature
    // Each import is declared as (i32, i32, i32, i32) -> i32
    for import in &prog.imports {
        // Raw import with Pack/Graph ABI calling convention. The internal symbol
        // is qualified by interface to avoid collisions across interfaces.
        out.push_str(&format!(
            "  (import \"{}\" \"{}\" (func ${} (param i32 i32 i32 i32) (result i32)))\n",
            import.module,
            import.name,
            raw_import_symbol(&import.module, &import.name)
        ));
    }

    // Emit data segments
    for seg in &prog.data_segments {
        out.push_str(&format!("  (data (i32.const {}) \"", seg.offset));
        for byte in &seg.bytes {
            out.push_str(&format!("\\{:02x}", byte));
        }
        out.push_str("\")\n");
    }

    // Pack metadata, in static data
    let metadata_bytes = encode_pack_metadata(prog);
    let metadata_len = metadata_bytes.len();
    let metadata_addr = STATIC_STRINGS.with(|t| {
        t.borrow_mut()
            .as_mut()
            .expect("static string table")
            .place(&metadata_bytes)
    });

    // Denied imports' stubs (0305): write the static answer's address and length into the
    // result slots and return status 0 (the host's scratch area: the caller doesn't free it).
    for (import, answer) in denied {
        let addr = STATIC_STRINGS.with(|t| {
            t.borrow_mut()
                .as_mut()
                .expect("static string table")
                .place(answer)
        });
        out.push_str(&format!(
            "  (func ${} (param i32 i32 i32 i32) (result i32)\n    local.get 2\n    i32.const {}\n    i32.store\n    local.get 3\n    i32.const {}\n    i32.store\n    i32.const 0)\n",
            raw_import_symbol(&import.module, &import.name),
            addr,
            answer.len()
        ));
    }

    // __pack_types function - returns pointer and length of CGRF-encoded metadata
    // This enables the REPL import system to auto-detect function signatures
    out.push_str(&format!(
        r#"  (func (export "__pack_types") (param $out_ptr_ptr i32) (param $out_len_ptr i32) (result i32)
    ;; Write metadata pointer to out_ptr_ptr
    local.get $out_ptr_ptr
    i32.const {}
    i32.store
    ;; Write metadata length to out_len_ptr
    local.get $out_len_ptr
    i32.const {}
    i32.store
    ;; Return 0 for success
    i32.const 0)
"#,
        metadata_addr, metadata_len
    ));

    // `$__heap_base`/`$__heap_ptr` are declared at the end of the module, once the
    // static data is known.

    // Encoder stack pointer for nested Tuple/List encoding (0xB000-0xBFFF = 4KB)
    // Each frame saves 12 bytes: (enc_tuple_header, enc_tuple_ci_pos, enc_save_root)
    out.push_str("  (global $enc_tuple_sp (mut i32) (i32.const 0xB000))\n");

    // Emit user-defined globals
    for global in &prog.globals {
        let mutability = if global.mutable { "mut" } else { "" };
        let wasm_type = wat_type(&global.ty);
        if global.mutable {
            out.push_str(&format!(
                "  (global {} ({} {}) ({}.const {}))\n",
                global.name, mutability, wasm_type, wasm_type, global.init_value
            ));
        } else {
            out.push_str(&format!(
                "  (global {} {} ({}.const {}))\n",
                global.name, wasm_type, wasm_type, global.init_value
            ));
        }
    }

    // Build maps for codegen
    let globals_map: HashMap<String, (Type, bool)> = prog
        .globals
        .iter()
        .map(|g| (g.name.clone(), (g.ty.clone(), g.mutable)))
        .collect();
    let records_map: HashMap<String, RecordDef> = prog
        .records
        .iter()
        .map(|r| (r.name.clone(), r.clone()))
        .collect();
    let variants_map: HashMap<String, VariantDef> = prog
        .variants
        .iter()
        .map(|v| (v.name.clone(), v.clone()))
        .collect();
    let _enc_records = EncRecordsScope::enter(&records_map);

    // Generate import wrapper functions. These have the original wisp signature
    // and are called by bare name (describe/self/...); raw-invoked imports call the
    // qualified raw symbol instead, leaving their wrapper as dead code. The wrapper
    // is named by the bare import name, so dedup by name: two interfaces exposing
    // the same function name (store.exists / filesystem.exists) would otherwise emit
    // two `$exists` wrappers. The bare-name-called wrappers all have unique names.
    let mut wrapped = std::collections::HashSet::new();
    let mut codecs = super::cgrf_variant::VariantCodecs::new(&records_map, &variants_map);
    let imports = prog.imports.iter().map(|import| (import, false));
    for (import, denied) in imports.chain(denied.iter().map(|(import, _)| (import, true))) {
        if !wrapped.insert(import.name.clone()) {
            continue;
        }
        if denied && !denied_answer_decodes(import) {
            generate_trap_wrapper(&mut out, import, "is not granted to this package (0305)");
        } else if super::cgrf_validate::check_import(import, &records_map, &variants_map).is_err() {
            generate_trap_wrapper(&mut out, import, "has a type no typed call can carry");
        } else {
            generate_import_wrapper(&mut out, import);
            import.params.iter().for_each(|p| codecs.add_encoded(&p.ty));
            codecs.add_decoded(&import.return_type);
        }
    }

    // Generate internal functions
    // These use their original names ($name) so that gen_expr's function calls work correctly
    for func in &prog.functions {
        let mut body = String::new();
        let mut env = CodegenEnv::new(&func.params);
        // RC: parameters are owned; drop the ones the body never uses. A
        // string-addr/any-addr outside any `let` keeps its object alive to the end
        // of the body, which then cannot end in a tail call.
        let keeps_alive = rc && has_direct_addr(&func.body);
        if rc {
            rc_enter_function(&func.body);
            let live = rc_live_in(&func.body);
            for (i, param) in func.params.iter().enumerate() {
                env.borrowed[i] = rc_param_borrowed(&func.name, i);
                if is_counted(&param.ty) && !live.contains(&param.name) && !env.borrowed[i] {
                    emit_drop_local(&mut body, "    ", i as u32, &param.ty);
                }
            }
        }
        gen_expr(
            &func.body,
            &mut body,
            4,
            &mut env,
            signatures,
            &globals_map,
            &records_map,
            &variants_map,
            !keeps_alive, // Function body is in tail position
        );
        if rc {
            rc_pop_addr_frame(&mut body, "    ");
        }

        out.push_str(&format!("  (func ${} ", func.name));
        for param in &func.params {
            out.push_str(&format!("(param ${} {}) ", param.name, wat_type(&param.ty)));
        }
        let result_clause = emit_wat_result(&func.return_type);
        if result_clause.is_empty() {
            out.push('\n');
        } else {
            out.push_str(&format!("{}\n", result_clause));
        }
        for local in &env.locals {
            out.push_str(&format!("    (local {})\n", wat_type(local)));
        }
        out.push_str(&body);
        out.push_str("  )\n");
    }

    emit_failure_functions(&mut out);

    // Validators for the exports' inputs (cgrf_validate.rs), then the wrappers
    let mut validators = super::cgrf_validate::Validators::new(&records_map, &variants_map);
    for export in &prog.exports {
        let func = find_function(prog, &export.func_name);
        if !func.params.is_empty() {
            let types: Vec<Type> = func.params.iter().map(|p| p.ty.clone()).collect();
            validators.add(&super::cgrf_validate::params_type(&types));
        }
        func.params.iter().for_each(|p| codecs.add_decoded(&p.ty));
        codecs.add_encoded(&func.return_type);
    }
    // import wrappers use its checked reads
    if !prog.exports.is_empty() || !prog.imports.is_empty() {
        validators.emit(&mut out);
    }
    if prog
        .exports
        .iter()
        .any(|e| !find_function(prog, &e.func_name).params.is_empty())
    {
        super::cgrf_validate::emit_refuse(&mut out, |text| {
            STATIC_STRINGS.with(|t| {
                t.borrow_mut()
                    .as_mut()
                    .expect("static string table")
                    .place(text)
            })
        });
    }
    codecs.emit(&mut out);

    // Generate Pack wrappers for exported functions
    for export in &prog.exports {
        let func = find_function(prog, &export.func_name);
        generate_pack_wrapper(&mut out, func, &export.export_name);
    }

    // Static data (every literal is interned by now), then the heap.
    let heap_base = STATIC_STRINGS.with(|t| {
        let t = t.borrow();
        let t = t.as_ref().expect("static string table");
        if !t.bytes.is_empty() {
            out.push_str(&format!("  (data (i32.const {}) \"", STATIC_DATA_OFFSET));
            for byte in &t.bytes {
                out.push_str(&format!("\\{:02x}", byte));
            }
            out.push_str("\")\n");
        }
        t.heap_base()
    });
    let data_end = prog
        .data_segments
        .iter()
        .map(|seg| seg.offset as u32 as u64 + seg.bytes.len() as u64)
        .max()
        .unwrap_or(0);
    emit_heap_runtime(&mut out, heap_base, data_end, debug_heap, rc);
    emit_rc_runtime(
        &mut out,
        heap_payload_start(heap_base),
        &prog.globals,
        &records_map,
        &variants_map,
    );

    out.push_str(")\n");
    out
}

/// Generate a Pack-compatible export wrapper for a function.
///
/// The wrapper has signature: (in_ptr, in_len, out_ptr_ptr, out_len_ptr) -> status
/// Guest-allocates ABI: guest allocates output buffer, writes ptr/len to provided slots.
/// Returns 0 on success, -1 on error, with the error text in the slots.
pub(crate) fn generate_pack_wrapper(out: &mut String, func: &Function, export_name: &str) {
    let wrapper_name = format!("{}__export", func.name);
    let internal_name = format!("${}", func.name);

    out.push_str(&format!(
        "  (func ${} (export \"{}\") (param $in_ptr i32) (param $in_len i32) (param $out_ptr_ptr i32) (param $out_len_ptr i32) (result i32)\n",
        wrapper_name, export_name
    ));

    // $out_ptr is now a local - we allocate the buffer ourselves
    out.push_str("    (local $out_ptr i32)\n");
    out.push_str("    (local $bytes_written i32)\n");

    // Declare local for the result value (locals must be at the top)
    out.push_str(&format!(
        "    (local $value {})\n",
        wat_type(&func.return_type)
    ));

    // Declare locals for parameters
    for param in &func.params {
        out.push_str(&format!(
            "    (local $param_{} {})\n",
            param.name,
            wat_type(&param.ty)
        ));
    }

    // Locals for recursive CGRF encoding of return value
    generate_cgrf_array_locals(out);
    emit_encoder_locals(out);

    // Locals for recursive CGRF decoding of input parameters
    emit_decoder_locals(out);
    // the argument tuple's node, while each argument is decoded
    out.push_str("    (local $args_node i32)\n");

    // Locals for the dynamic `any` boundary codec (len-prefixed CGRF blob)
    let needs_any = func.params.iter().any(|p| matches!(p.ty, Type::Any))
        || matches!(func.return_type, Type::Any);
    if needs_any {
        out.push_str("    (local $any_ptr i32)\n");
        out.push_str("    (local $any_len i32)\n");
    }

    // Refuse input that isn't a valid value of the parameters' types
    // (cgrf_validate.rs) before any decoder reads it.
    if !func.params.is_empty() {
        let types: Vec<Type> = func.params.iter().map(|p| p.ty.clone()).collect();
        super::cgrf_validate::emit_check(out, &super::cgrf_validate::params_type(&types));
    }

    // Decode input parameters from CGRF, every read checked against the input
    let decode_start = out.len();
    if !func.params.is_empty() {
        out.push_str("    ;; Decode input parameters from CGRF\n");

        if let Some(param) = super::cgrf_validate::bare_param(&func.params, |p| &p.ty) {
            if matches!(param.ty, Type::Any) {
                emit_decode_any_param(out, &param.name);
            } else {
                emit_find_root(out);
                // Theater passes the arguments as a tuple, so a root tuple holds the
                // parameter: [kind:4][payload_len:4][count:4][child indices]
                out.push_str(&format!(
                        "    ;; Unwrap an argument tuple\n    local.get $in_ptr\n    local.get $dec_node_offset\n    i32.add\n    i32.load8_u\n    i32.const {CGRF_TUPLE}\n    i32.eq\n    if\n    local.get $in_ptr\n    local.get $dec_node_offset\n    i32.add\n    i32.load offset=12\n    local.set $dec_child_idx\n"
                    ));
                generate_dec_find_node_by_index(out);
                out.push_str("    end\n");
                emit_decode_param(out, param);
            }
        } else {
            // Several parameters, or one that is a tuple: the root is the argument
            // tuple, and each is found by its child index.
            out.push_str("    ;; Each param by the argument tuple's child index\n");
            emit_find_root(out);
            out.push_str("    local.get $dec_node_offset\n    local.set $args_node\n");
            for (i, param) in func.params.iter().enumerate() {
                out.push_str(&format!("    ;; argument {} '{}'\n", i, param.name));
                // the tuple's payload: [count][child indices]
                out.push_str(&format!(
                    "    local.get $in_ptr\n    local.get $args_node\n    i32.add\n    i32.load offset={}\n    local.set $dec_child_idx\n",
                    12 + 4 * i
                ));
                generate_dec_find_node_by_index(out);
                emit_decode_param(out, param);
            }
        }
    }

    if !func.params.is_empty() {
        let section = out.split_off(decode_start);
        out.push_str(&super::cgrf_validate::checked_reads(&section));
        out.push_str(&format!("    global.get $__cgrf_bad\n    if\n      i32.const 0\n      global.set $__cgrf_bad\n{}    end\n", super::cgrf_validate::RETURN_REFUSED));
    }

    // Push parameters and call the internal function
    for param in &func.params {
        out.push_str(&format!("    local.get $param_{}\n", param.name));
    }
    out.push_str(&format!("    call {}\n", internal_name));
    // RC: the function only borrowed these; the wrapper's references go now.
    if rc_on() {
        for (i, param) in func.params.iter().enumerate() {
            if is_counted(&param.ty) && rc_param_borrowed(&func.name, i) {
                out.push_str(&format!("    local.get $param_{}\n", param.name));
                emit_drop(out, "    ", &param.ty);
            }
        }
    }
    // Only set $value if the function returns a non-unit type
    if !is_unit_type(&func.return_type) {
        out.push_str("    local.set $value\n");
    }

    // A dynamic `any` result is already a len-prefixed CGRF blob [len:u32][cgrf].
    // The bytes are self-describing, so the boundary just copies them straight to
    // a freshly allocated output buffer; no node encoding or header write needed.
    if matches!(&func.return_type, Type::Any) {
        out.push_str("    ;; Encode `any`: copy the len-prefixed CGRF blob to output\n");
        out.push_str("    local.get $value\n");
        out.push_str("    i32.load\n"); // CGRF byte length
        out.push_str("    local.set $any_len\n");
        out.push_str("    local.get $any_len\n");
        out.push_str("    call $__alloc\n");
        out.push_str("    local.set $out_ptr\n");
        out.push_str("    local.get $out_ptr\n"); // dest
        out.push_str("    local.get $value\n");
        out.push_str("    i32.const 4\n");
        out.push_str("    i32.add\n"); // src = value + 4 (past the length prefix)
        out.push_str("    local.get $any_len\n"); // len
        out.push_str("    memory.copy\n");
        out.push_str("    local.get $out_ptr_ptr\n");
        out.push_str("    local.get $out_ptr\n");
        out.push_str("    i32.store\n");
        out.push_str("    local.get $out_len_ptr\n");
        out.push_str("    local.get $any_len\n");
        out.push_str("    i32.store\n");
        rc_export_finish(out, &func.return_type);
        out.push_str("    i32.const 0\n");
        out.push_str("  )\n");
        return;
    }

    // Allocate output buffer (guest-allocates ABI)
    // For variable-size types, compute the exact size needed dynamically
    match &func.return_type {
        Type::S32 | Type::F32 => {
            // Fixed size: header(16) + node(8) + payload(4) = 28, round up to 32
            out.push_str("    i32.const 32\n");
            out.push_str("    call $__alloc\n");
            out.push_str("    local.set $out_ptr\n");
        }
        Type::S64 | Type::F64 => {
            // Fixed size: header(16) + node(8) + payload(8) = 32, round up to 40
            out.push_str("    i32.const 40\n");
            out.push_str("    call $__alloc\n");
            out.push_str("    local.set $out_ptr\n");
        }
        Type::Str => {
            // Dynamic size: header(16) + node(8) + len_field(4) + string_data
            // = 28 + string_length
            out.push_str("    ;; Allocate exact size for string: 28 + string_length\n");
            out.push_str("    local.get $value\n");
            out.push_str("    i32.load\n"); // load string length
            out.push_str("    i32.const 28\n");
            out.push_str("    i32.add\n");
            out.push_str("    call $__alloc\n");
            out.push_str("    local.set $out_ptr\n");
        }
        Type::List(elem_ty) => {
            // Dynamic size based on list length and element size
            // CGRF list: header(16) + list_node(8 + 4 + 4*n) + n * element_nodes
            // For simplicity, estimate element node size and multiply
            let elem_node_size = cgrf_element_node_size(elem_ty);
            out.push_str("    ;; Allocate size for list based on length\n");
            out.push_str("    local.get $value\n");
            out.push_str("    i32.load\n"); // load list length (first field)
            out.push_str(&format!("    i32.const {}\n", elem_node_size + 4)); // per-element overhead
            out.push_str("    i32.mul\n");
            out.push_str("    i32.const 32\n"); // base overhead (header + list node header)
            out.push_str("    i32.add\n");
            out.push_str("    call $__alloc\n");
            out.push_str("    local.set $out_ptr\n");
        }
        _ => {
            // A first guess: the encoder grows the buffer as it writes (issue #89)
            out.push_str("    i32.const 256\n");
            out.push_str("    call $__alloc\n");
            out.push_str("    local.set $out_ptr\n");
        }
    }

    // Encode result using recursive CGRF encoder
    out.push_str("    ;; Encode result value to CGRF (recursive encoder)\n");
    out.push_str("    i32.const 16\n");
    out.push_str("    local.set $buf_cursor\n");
    out.push_str("    i32.const 0\n");
    out.push_str("    local.set $node_idx\n");
    generate_cgrf_encode_recursive(out, &func.return_type, "$value");
    // Write CGRF header at offset 0
    out.push_str("    ;; Write CGRF header\n");
    // Magic
    out.push_str("    local.get $out_ptr\n");
    out.push_str(&format!("    i32.const {}\n", CGRF_MAGIC));
    out.push_str("    i32.store\n");
    // Version
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    i32.const 4\n");
    out.push_str("    i32.add\n");
    out.push_str(&format!("    i32.const {}\n", CGRF_VERSION as i32));
    out.push_str("    i32.store16\n");
    // Flags
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    i32.const 6\n");
    out.push_str("    i32.add\n");
    out.push_str("    i32.const 0\n");
    out.push_str("    i32.store16\n");
    // Node count
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    i32.const 8\n");
    out.push_str("    i32.add\n");
    out.push_str("    local.get $node_idx\n");
    out.push_str("    i32.store\n");
    // Root index
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    i32.const 12\n");
    out.push_str("    i32.add\n");
    out.push_str("    local.get $enc_root_idx\n");
    out.push_str("    i32.store\n");
    // Push bytes_written ($buf_cursor) for the ABI return
    out.push_str("    local.get $buf_cursor\n");

    // Guest-allocates ABI: save bytes_written, write ptr/len to slots, return 0
    out.push_str("    local.set $bytes_written\n");
    out.push_str("    ;; Write output pointer to out_ptr_ptr slot\n");
    out.push_str("    local.get $out_ptr_ptr\n");
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    i32.store\n");
    out.push_str("    ;; Write output length to out_len_ptr slot\n");
    out.push_str("    local.get $out_len_ptr\n");
    out.push_str("    local.get $bytes_written\n");
    out.push_str("    i32.store\n");
    rc_export_finish(out, &func.return_type);
    out.push_str("    ;; Return 0 for success\n");
    out.push_str("    i32.const 0\n");

    out.push_str("  )\n");
}

/// Find the root node: its offset in `$dec_node_offset`.
fn emit_find_root(out: &mut String) {
    out.push_str("    local.get $in_ptr\n    i32.load offset=12\n    local.set $dec_child_idx\n");
    generate_dec_find_node_by_index(out);
}

/// Decode the node at `$dec_node_offset` into the parameter's local: a 64-bit or float
/// scalar straight into it (`$dec_result` is an i32), anything else recursively.
fn emit_decode_param(out: &mut String, param: &Parameter) {
    let direct = match &param.ty {
        Type::S64 | Type::U64 => Some("i64.load"),
        Type::F32 => Some("f32.load"),
        Type::F64 => Some("f64.load"),
        _ => None,
    };
    if let Some(load) = direct {
        out.push_str(&format!(
            "    local.get $in_ptr\n    local.get $dec_node_offset\n    i32.add\n    {load} offset=8\n"
        ));
    } else {
        generate_cgrf_decode_recursive(out, &param.ty);
        out.push_str("    local.get $dec_result\n");
    }
    out.push_str(&format!("    local.set $param_{}\n", param.name));
}

/// An export's only parameter, an `any`: the whole input buffer is the value. Copy it
/// into a length-prefixed blob [len:u32][cgrf bytes], as constructed values are.
fn emit_decode_any_param(out: &mut String, param_name: &str) {
    // The bytes before the length, as in the string decoder.
    out.push_str(&format!(
        "    ;; Decode `any`: copy input CGRF into a len-prefixed blob\n    local.get $in_len\n    i32.const 4\n    i32.add\n    call $__alloc\n    local.set $any_ptr\n    local.get $any_ptr\n    i32.const 4\n    i32.add\n    local.get $in_ptr\n    local.get $in_len\n    memory.copy\n    local.get $any_ptr\n    local.get $in_len\n    i32.store\n    local.get $any_ptr\n    local.set $param_{param_name}\n"
    ));
}

/// The internal symbol for an import's raw CGRF entry point, qualified by
/// interface so same-named functions in different interfaces don't collide
/// (e.g. store.exists vs filesystem.exists). The WASM import's module/name are
/// unchanged; only this internal func symbol is disambiguated.
pub(crate) fn raw_import_symbol(module: &str, name: &str) -> String {
    let iface: String = module
        .chars()
        .map(|c| if c.is_alphanumeric() { c } else { '_' })
        .collect();
    format!("__raw_{}_{}", iface, name)
}

/// Generate an import wrapper function.
///
/// The wrapper has the original wisp signature but internally:
/// 1. Encodes arguments to CGRF in a buffer
/// 2. Calls the raw import (which has Pack/Graph ABI signature)
/// 3. Decodes the result (if any)
pub(crate) fn generate_import_wrapper(out: &mut String, import: &Import) {
    let wrapper_name = &import.name;
    let raw_name = format!("${}", raw_import_symbol(&import.module, &import.name));

    // Start function with original signature
    out.push_str(&format!("  (func ${} ", wrapper_name));
    for param in &import.params {
        out.push_str(&format!("(param ${} {}) ", param.name, wat_type(&param.ty)));
    }

    // Handle result type - unit (empty tuple) means no return value
    let result_clause = emit_wat_result(&import.return_type);
    if result_clause.is_empty() {
        out.push('\n');
    } else {
        out.push_str(&format!("{}\n", result_clause));
    }

    // Local variables for encoding (guest-allocates ABI)
    out.push_str("    (local $in_buf i32)\n");
    out.push_str("    (local $in_len i32)\n");
    out.push_str("    (local $out_ptr i32)\n");
    out.push_str("    (local $out_len i32)\n");
    out.push_str("    (local $status i32)\n");
    out.push_str("    (local $result_slots i32)\n");
    generate_cgrf_array_locals(out);

    // Check if we need decoder locals for complex return types
    let needs_complex_decode = matches!(
        &import.return_type,
        Type::Tuple(_)
            | Type::Option(_)
            | Type::List(_)
            | Type::Result(_, _)
            | Type::Record(_)
            | Type::Variant(_)
            | Type::Str
    );
    if needs_complex_decode {
        out.push_str("    (local $in_ptr i32)\n"); // for decoder - points to output buffer
        emit_decoder_locals(out);
    }

    // Local for the dynamic `any` boundary codec (len-prefixed CGRF blob)
    let needs_any = matches!(import.return_type, Type::Any)
        || import.params.iter().any(|p| matches!(p.ty, Type::Any));
    if needs_any {
        out.push_str("    (local $any_ptr i32)\n");
    }

    // Check if we need encoder locals for complex parameter types
    // Also need encoder locals when we have multiple params (including strings) since they
    // get wrapped in a tuple using the recursive encoder
    let needs_complex_encode = import.params.iter().any(|p| {
        matches!(
            &p.ty,
            Type::Tuple(_)
                | Type::Option(_)
                | Type::List(_)
                | Type::Result(_, _)
                | Type::Record(_)
                | Type::Variant(_)
                | Type::Str
        )
    }) || import.params.len() > 1
        // A single non-s32 scalar param (bool/u16/u32/u64/f32/f64/u8) uses the
        // generic single-arg encoder below, which needs $buf_cursor et al.
        || (import.params.len() == 1 && !matches!(import.params[0].ty, Type::S32));
    if needs_complex_encode {
        emit_encoder_locals(out);
    }

    // Allocate I/O buffers from heap (avoids collisions when modules are composed)
    // Result ptr/len slots: 8 bytes (ptr at offset 0, len at offset 4)
    out.push_str("    ;; Allocate result slots from heap (8 bytes)\n");
    out.push_str("    i32.const 8\n");
    out.push_str("    call $__alloc\n");
    out.push_str("    local.set $result_slots\n");
    // A reused block holds stale bytes; a failed call (status -1) writes nothing.
    out.push_str("    local.get $result_slots\n");
    out.push_str("    i64.const 0\n");
    out.push_str("    i64.store\n");

    // Input buffer for the CGRF-encoded arguments. A string argument sizes it
    // exactly below; the CGRF encoder grows it as it writes (issue #89).
    let input_buf_size = 4096;
    out.push_str(&format!(
        "    ;; Allocate input buffer from heap ({} bytes)\n",
        input_buf_size
    ));
    out.push_str(&format!("    i32.const {}\n", input_buf_size));
    out.push_str("    call $__alloc\n");
    out.push_str("    local.set $in_buf\n");

    // Encode arguments to CGRF
    // For single string argument (like log), encode as a string node
    if import.params.len() == 1 && matches!(import.params[0].ty, Type::Str) {
        // String is passed as (ptr, len) in WASM
        // We need to encode it as CGRF string node
        let param_name = &import.params[0].name;

        // Room for header(16) + node header(8) + length(4) + the bytes
        out.push_str("    local.get $in_buf\n    i32.const 28\n");
        out.push_str(&format!("    local.get ${}\n", param_name));
        out.push_str("    i32.load\n    i32.add\n    call $__buf_reserve\n    local.set $in_buf\n");

        // Write CGRF header
        out.push_str("    ;; Write CGRF header for string argument\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_MAGIC)); // "CGRF"
        out.push_str("    i32.store\n");

        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 4\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_VERSION)); // version
        out.push_str("    i32.store16\n");

        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 6\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n"); // flags
        out.push_str("    i32.store16\n");

        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 8\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 1\n"); // node_count
        out.push_str("    i32.store\n");

        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 12\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n"); // root_index
        out.push_str("    i32.store\n");

        // Write string node (kind=0x06 for String)
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 16\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 6\n"); // kind = String
        out.push_str("    i32.store8\n");

        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 17\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n"); // flags
        out.push_str("    i32.store8\n");

        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 18\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n"); // reserved
        out.push_str("    i32.store16\n");

        // Payload length = 4 (length prefix) + string length
        // CGRF string format: payload_len includes a 4-byte length prefix
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 20\n");
        out.push_str("    i32.add\n");
        // String in wisp is a pointer to (len: i32, data: bytes...)
        // Payload length = 4 + string_len
        out.push_str(&format!("    local.get ${}\n", param_name));
        out.push_str("    i32.load\n"); // load string length
        out.push_str("    i32.const 4\n");
        out.push_str("    i32.add\n"); // payload_len = 4 + string_len
        out.push_str("    i32.store\n");

        // Write string length at offset 24 (part of payload)
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 24\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    local.get ${}\n", param_name));
        out.push_str("    i32.load\n"); // string length
        out.push_str("    i32.store\n");

        // Copy string data to offset 28
        out.push_str("    ;; Copy string data to CGRF buffer\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 28\n");
        out.push_str("    i32.add\n"); // destination (after length prefix)
        out.push_str(&format!("    local.get ${}\n", param_name)); // source ptr (string data location)
        out.push_str("    i32.const 4\n");
        out.push_str("    i32.add\n"); // skip wisp string length prefix
        out.push_str(&format!("    local.get ${}\n", param_name));
        out.push_str("    i32.load\n"); // load length
        out.push_str("    memory.copy\n");

        // Calculate total buffer length: 16 (header) + 8 (node header) + 4 (string len) + string_len
        // = 28 + string_len
        out.push_str("    i32.const 28\n"); // header + node header + length prefix
        out.push_str(&format!("    local.get ${}\n", param_name));
        out.push_str("    i32.load\n"); // string length
        out.push_str("    i32.add\n");
        out.push_str("    local.set $in_len\n");
    } else if import.params.is_empty() {
        // No arguments - encode empty tuple
        out.push_str("    ;; No arguments - encode empty tuple\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_MAGIC));
        out.push_str("    i32.store\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 4\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_VERSION));
        out.push_str("    i32.store16\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 6\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store16\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 8\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 1\n"); // one node (empty tuple)
        out.push_str("    i32.store\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 12\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store\n");
        // Tuple node with 0 children
        // Node format: [kind:1][flags:1][reserved:2][payload_len:4][payload...]
        // Tuple payload: [element_count:4][child_indices:4*N]
        // For empty tuple: payload = [0:u32], payload_len = 4
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 16\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_TUPLE)); // kind = Tuple (0x0B)
        out.push_str("    i32.store8\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 17\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n"); // flags
        out.push_str("    i32.store8\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 18\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n"); // reserved
        out.push_str("    i32.store16\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 20\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 4\n"); // payload_len = 4 (for element_count field)
        out.push_str("    i32.store\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 24\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n"); // element_count = 0
        out.push_str("    i32.store\n");
        out.push_str("    i32.const 28\n"); // total length: 16 header + 8 node header + 4 payload
        out.push_str("    local.set $in_len\n");
    } else if import.params.len() == 1 && matches!(import.params[0].ty, Type::S32) {
        // Single s32 argument — encode as CGRF S32 node
        let param_name = &import.params[0].name;
        out.push_str("    ;; Encode single s32 argument to CGRF\n");
        // CGRF header (16 bytes)
        out.push_str("    local.get $in_buf\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_MAGIC));
        out.push_str("    i32.store\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 4\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_VERSION as i32));
        out.push_str("    i32.store16\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 6\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store16\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 8\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 1\n"); // node_count = 1
        out.push_str("    i32.store\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 12\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n"); // root_index = 0
        out.push_str("    i32.store\n");
        // S32 node: kind=0x02, flags=0, reserved=0, payload_len=4, value
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 16\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_S32 as i32));
        out.push_str("    i32.store8\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 17\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store8\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 18\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store16\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 20\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 4\n"); // payload_len = 4
        out.push_str("    i32.store\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 24\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    local.get ${}\n", param_name));
        out.push_str("    i32.store\n");
        out.push_str("    i32.const 28\n"); // total = 16 header + 8 node header + 4 payload
        out.push_str("    local.set $in_len\n");
    } else if import.params.iter().all(|p| matches!(p.ty, Type::S32)) {
        // Multiple s32 arguments — encode as CGRF tuple of S32 nodes
        // CGRF layout: children first, tuple root last
        // header(16) + n * s32_node(12) + tuple_node(8 + 4 + 4*n)
        let n = import.params.len();
        let s32_node_size = 12; // 8 header + 4 payload
        let tuple_payload_len = 4 + 4 * n; // element count, then child indices, 4 bytes each
        let tuple_node_total = 8 + tuple_payload_len;
        let total_len = 16 + n * s32_node_size + tuple_node_total;

        out.push_str(&format!(
            "    ;; Encode {} s32 arguments as CGRF tuple (children first)\n",
            n
        ));
        // CGRF header
        out.push_str("    local.get $in_buf\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_MAGIC));
        out.push_str("    i32.store\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 4\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_VERSION as i32));
        out.push_str("    i32.store16\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 6\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store16\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 8\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", n + 1)); // node_count = n children + 1 tuple
        out.push_str("    i32.store\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 12\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", n)); // root_index = n (tuple is last)
        out.push_str("    i32.store\n");

        // Write S32 child nodes first, starting at offset 16
        for (i, param) in import.params.iter().enumerate() {
            let node_offset = 16 + i * s32_node_size;
            // kind = S32
            out.push_str("    local.get $in_buf\n");
            out.push_str(&format!("    i32.const {}\n", node_offset));
            out.push_str("    i32.add\n");
            out.push_str(&format!("    i32.const {}\n", CGRF_S32 as i32));
            out.push_str("    i32.store8\n");
            // flags
            out.push_str("    local.get $in_buf\n");
            out.push_str(&format!("    i32.const {}\n", node_offset + 1));
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 0\n");
            out.push_str("    i32.store8\n");
            // reserved
            out.push_str("    local.get $in_buf\n");
            out.push_str(&format!("    i32.const {}\n", node_offset + 2));
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 0\n");
            out.push_str("    i32.store16\n");
            // payload_len = 4
            out.push_str("    local.get $in_buf\n");
            out.push_str(&format!("    i32.const {}\n", node_offset + 4));
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.store\n");
            // payload value
            out.push_str("    local.get $in_buf\n");
            out.push_str(&format!("    i32.const {}\n", node_offset + 8));
            out.push_str("    i32.add\n");
            out.push_str(&format!("    local.get ${}\n", param.name));
            out.push_str("    i32.store\n");
        }

        // Write tuple node last, after all children
        let tuple_offset = 16 + n * s32_node_size;
        out.push_str("    local.get $in_buf\n");
        out.push_str(&format!("    i32.const {}\n", tuple_offset));
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_TUPLE as i32));
        out.push_str("    i32.store8\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str(&format!("    i32.const {}\n", tuple_offset + 1));
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store8\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str(&format!("    i32.const {}\n", tuple_offset + 2));
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store16\n");
        out.push_str("    local.get $in_buf\n");
        out.push_str(&format!("    i32.const {}\n", tuple_offset + 4));
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", tuple_payload_len));
        out.push_str("    i32.store\n");

        // Write the element count, then the child indices (0, 1, 2, ...)
        out.push_str("    local.get $in_buf\n");
        out.push_str(&format!("    i32.const {}\n", tuple_offset + 8));
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", n));
        out.push_str("    i32.store\n");
        for i in 0..n {
            out.push_str("    local.get $in_buf\n");
            out.push_str(&format!("    i32.const {}\n", tuple_offset + 12 + i * 4));
            out.push_str("    i32.add\n");
            out.push_str(&format!("    i32.const {}\n", i)); // child node index
            out.push_str("    i32.store\n");
        }

        out.push_str(&format!("    i32.const {}\n", total_len));
        out.push_str("    local.set $in_len\n");
    } else if let Some(param) = super::cgrf_validate::bare_param(&import.params, |p| &p.ty) {
        // Use the shared encoder so primitive lists always use v3 Array nodes.
        generate_import_generic_encode(out, param);
    } else {
        // Multiple complex arguments, or one that is a tuple - wrap in a CGRF tuple
        // Each param is already a local pointing to its value.
        // We need to:
        // 1. Encode each param as a child node
        // 2. Create a tuple node referencing all children
        let n = import.params.len();
        out.push_str(&format!(
            "    ;; Encode {} complex arguments as CGRF tuple\n",
            n
        ));

        // Set up encoding: use $in_buf as $out_ptr, cursor at 16 (after header)
        out.push_str("    local.get $in_buf\n");
        out.push_str("    local.set $out_ptr\n");
        out.push_str("    i32.const 16\n");
        out.push_str("    local.set $buf_cursor\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    local.set $node_idx\n");

        // Write tuple node header first (will patch later)
        // Reserve space for: header(8) + child_count(4) + N*child_idx(4*N)
        let tuple_payload_len = 4 + 4 * n;
        out.push_str("    ;; Write tuple node header (placeholder)\n");
        generate_enc_reserve_const(out, 8 + tuple_payload_len);
        out.push_str("    local.get $buf_cursor\n");
        out.push_str("    local.set $enc_tuple_header\n");
        out.push_str("    local.get $out_ptr\n");
        out.push_str("    local.get $buf_cursor\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_TUPLE as i32));
        out.push_str("    i32.store8\n");
        out.push_str("    local.get $out_ptr\n");
        out.push_str("    local.get $buf_cursor\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 1\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store8\n");
        out.push_str("    local.get $out_ptr\n");
        out.push_str("    local.get $buf_cursor\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 2\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store16\n");
        // payload_len - will be patched later but set placeholder
        out.push_str("    local.get $out_ptr\n");
        out.push_str("    local.get $buf_cursor\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 4\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", tuple_payload_len));
        out.push_str("    i32.store\n");
        // child_count
        out.push_str("    local.get $out_ptr\n");
        out.push_str("    local.get $buf_cursor\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 8\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", n));
        out.push_str("    i32.store\n");
        // Save position of child_indices array
        out.push_str("    local.get $buf_cursor\n");
        out.push_str("    i32.const 12\n");
        out.push_str("    i32.add\n");
        out.push_str("    local.set $enc_tuple_ci_pos\n");

        // Save tuple's node index
        out.push_str("    local.get $node_idx\n");
        out.push_str("    local.set $enc_save_root\n");
        // Increment node_idx
        out.push_str("    local.get $node_idx\n");
        out.push_str("    i32.const 1\n");
        out.push_str("    i32.add\n");
        out.push_str("    local.set $node_idx\n");
        // Advance cursor past tuple node header + payload
        out.push_str("    local.get $buf_cursor\n");
        out.push_str(&format!("    i32.const {}\n", 8 + tuple_payload_len));
        out.push_str("    i32.add\n");
        out.push_str("    local.set $buf_cursor\n");

        // Encode each param as a child and store its index
        for (i, param) in import.params.iter().enumerate() {
            out.push_str(&format!("    ;; Encode param {} ({})\n", i, param.name));
            let param_local = format!("${}", param.name);
            // A tuple or record argument's encoder sets the tuple locals to its own
            // node's (and restores them only for its own children), so this wrapper's
            // tuple state is saved around it, or the next index lands in the
            // argument's array and the root becomes the argument (a cyclic graph).
            let save = codec_reaches(&param.ty, &|t| {
                matches!(t, Type::Tuple(_) | Type::Record(_))
            });
            if save {
                emit_codec_push(out, &IMPORT_TUPLE_LOCALS);
            }
            generate_cgrf_encode_recursive(out, &param.ty, &param_local);
            if save {
                emit_codec_pop(out, &IMPORT_TUPLE_LOCALS);
            }

            // Write child's node index to child_indices[i]
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $enc_tuple_ci_pos\n");
            out.push_str("    i32.add\n");
            if i > 0 {
                out.push_str(&format!("    i32.const {}\n", i * 4));
                out.push_str("    i32.add\n");
            }
            out.push_str("    local.get $enc_root_idx\n");
            out.push_str("    i32.store\n");
        }

        // Set root index to tuple's node index
        out.push_str("    local.get $enc_save_root\n");
        out.push_str("    local.set $enc_root_idx\n");
        // The encoder may have moved the buffer
        out.push_str("    local.get $out_ptr\n");
        out.push_str("    local.set $in_buf\n");

        // Write CGRF header
        out.push_str("    ;; Write CGRF header\n");
        // Magic
        out.push_str("    local.get $in_buf\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_MAGIC));
        out.push_str("    i32.store\n");
        // Version
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 4\n");
        out.push_str("    i32.add\n");
        out.push_str(&format!("    i32.const {}\n", CGRF_VERSION as i32));
        out.push_str("    i32.store16\n");
        // Flags
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 6\n");
        out.push_str("    i32.add\n");
        out.push_str("    i32.const 0\n");
        out.push_str("    i32.store16\n");
        // Node count
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 8\n");
        out.push_str("    i32.add\n");
        out.push_str("    local.get $node_idx\n");
        out.push_str("    i32.store\n");
        // Root index (the tuple)
        out.push_str("    local.get $in_buf\n");
        out.push_str("    i32.const 12\n");
        out.push_str("    i32.add\n");
        out.push_str("    local.get $enc_root_idx\n");
        out.push_str("    i32.store\n");

        // Set in_len from buf_cursor
        out.push_str("    local.get $buf_cursor\n");
        out.push_str("    local.set $in_len\n");
    }

    // RC: the arguments are owned; they are encoded now, so drop them.
    if rc_on() {
        for param in &import.params {
            if is_counted(&param.ty) {
                out.push_str(&format!("    local.get ${}\n", param.name));
                emit_drop(out, "    ", &param.ty);
            }
        }
    }

    // Call the raw import (guest-allocates ABI)
    out.push_str("    ;; Call raw import with ptr/len slots\n");
    out.push_str("    local.get $in_buf\n");
    out.push_str("    local.get $in_len\n");
    out.push_str("    local.get $result_slots\n"); // result_ptr slot
    out.push_str("    local.get $result_slots\n");
    out.push_str("    i32.const 4\n");
    out.push_str("    i32.add\n"); // result_len slot = result_slots + 4
    out.push_str(&format!("    call {}\n", raw_name));
    out.push_str("    local.set $status\n");

    // Read the result ptr and len from the slots
    out.push_str("    local.get $result_slots\n");
    out.push_str("    i32.load\n");
    out.push_str("    local.set $out_ptr\n");
    out.push_str("    local.get $result_slots\n");
    out.push_str("    i32.const 4\n");
    out.push_str("    i32.add\n");
    out.push_str("    i32.load\n");
    out.push_str("    local.set $out_len\n");

    // The host has read the arguments: free them and the slots (§4).
    out.push_str("    local.get $in_buf\n");
    out.push_str("    call $__free\n");
    out.push_str("    local.get $result_slots\n");
    out.push_str("    call $__free\n");

    // Decode result from CGRF output buffer
    // The result is a single CGRF node: header(16) + node_header(8) + payload
    // The scalar value is at $out_ptr + 24
    // Unit type (empty tuple) has no return value
    if !is_unit_type(&import.return_type) {
        generate_import_failed(out, &import.return_type);
        // Every read of the result is checked against its buffer (cgrf_validate.rs).
        out.push_str("    local.get $out_ptr\n    global.set $__cgrf_in\n    local.get $out_len\n    global.set $__cgrf_len\n    i32.const 0\n    global.set $__cgrf_bad\n");
        let decode_start = out.len();
        out.push_str("    ;; Decode result from CGRF\n");
        match &import.return_type {
            Type::Int => contract_only(),
            Type::S32 => {
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    i32.const 24\n");
                out.push_str("    i32.add\n");
                out.push_str("    i32.load\n");
            }
            Type::S64 | Type::U64 => {
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    i32.const 24\n");
                out.push_str("    i32.add\n");
                out.push_str("    i64.load\n");
            }
            Type::U8 | Type::Bool => {
                // 1-byte payload, returned as i32 (wat_type is i32)
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    i32.const 24\n");
                out.push_str("    i32.add\n");
                out.push_str("    i32.load8_u\n");
            }
            Type::U16 => {
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    i32.const 24\n");
                out.push_str("    i32.add\n");
                out.push_str("    i32.load16_u\n");
            }
            Type::U32 => {
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    i32.const 24\n");
                out.push_str("    i32.add\n");
                out.push_str("    i32.load\n");
            }
            Type::F32 => {
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    i32.const 24\n");
                out.push_str("    i32.add\n");
                out.push_str("    f32.load\n");
            }
            Type::F64 => {
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    i32.const 24\n");
                out.push_str("    i32.add\n");
                out.push_str("    f64.load\n");
            }
            Type::Tuple(_)
            | Type::Option(_)
            | Type::List(_)
            | Type::Result(_, _)
            | Type::Record(_)
            | Type::Variant(_)
            | Type::Str => {
                // Use recursive decoder for complex types
                // Set up $in_ptr to point to the output buffer (becomes input for decoding)
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    local.set $in_ptr\n");
                // Read root index from header (offset 12) and find that node
                out.push_str("    local.get $in_ptr\n");
                out.push_str("    i32.const 12\n");
                out.push_str("    i32.add\n");
                out.push_str("    i32.load\n");
                out.push_str("    local.set $dec_child_idx\n");
                // Scan to find the root node
                generate_dec_find_node_by_index(out);
                // Decode the value recursively from the root node
                generate_cgrf_decode_recursive(out, &import.return_type);
                // Result is in $dec_result
                out.push_str("    local.get $dec_result\n");
            }
            Type::Any => {
                // Wrap the returned CGRF (out_ptr, out_len) into the uniform
                // len-prefixed blob [len:u32][cgrf bytes] the guest holds for `any`.
                out.push_str("    local.get $out_len\n");
                out.push_str("    i32.const 4\n");
                out.push_str("    i32.add\n");
                out.push_str("    call $__alloc\n");
                out.push_str("    local.set $any_ptr\n");
                out.push_str("    local.get $any_ptr\n");
                out.push_str("    i32.const 4\n");
                out.push_str("    i32.add\n");
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    local.get $out_len\n");
                out.push_str("    memory.copy\n");
                out.push_str("    local.get $any_ptr\n");
                out.push_str("    local.get $out_len\n");
                out.push_str("    i32.store\n");
                out.push_str("    local.get $any_ptr\n");
            }
            Type::Resource(_) | Type::Borrow(_) => {
                unreachable!("codec_levels refuses {:?}", import.return_type)
            }
        }
        let section = out.split_off(decode_start);
        out.push_str(&super::cgrf_validate::checked_reads(&section));
        out.push_str(
            "    global.get $__cgrf_bad\n    if\n      call $__granite_bad_host_value\n    end\n",
        );
    }

    // Status 1: the host put the result in a buffer from our `__pack_alloc`, so
    // it is ours to free now that it is decoded (decoders copy). Status 0: it is
    // the host's fixed scratch area. The decoded value stays on the stack.
    out.push_str("    local.get $status\n");
    out.push_str("    i32.const 1\n");
    out.push_str("    i32.eq\n");
    out.push_str("    if\n");
    out.push_str("      local.get $out_ptr\n");
    out.push_str("      call $__free\n");
    out.push_str("    end\n");

    out.push_str("  )\n");
}

/// The message an import wrapper's `(err ...)` carries when the call failed.
pub(crate) const IMPORT_FAILED_MESSAGE: &str = "host call failed";

/// A failed host call (status -1, e.g. a string argument that is not UTF-8)
/// writes no result: the slots hold 0, so decoding would read from address 0.
/// Return early instead: a `(result T string)` gives `(err "host call failed")`,
/// built the way the decoder builds one ([tag][payload], the string [len][bytes]);
/// `any` keeps its empty blob, which `unmarshal` reports; any other type traps,
/// since there is no value to give.
pub(crate) fn generate_import_failed(out: &mut String, ty: &Type) {
    if matches!(ty, Type::Any) {
        return;
    }
    out.push_str("    ;; A failed call has no result to decode\n");
    out.push_str("    local.get $status\n    i32.const 0\n    i32.lt_s\n    if\n");
    match ty {
        Type::Result(ok_ty, err_ty) if matches!(err_ty.as_ref(), Type::Str) => {
            let payload_size = std::cmp::max(type_size(ok_ty), type_size(err_ty));
            emit_alloc_const(out, "      ", 4 + payload_size);
            out.push_str("      local.set $dec_result\n");
            out.push_str("      local.get $dec_result\n      i32.const 1\n      i32.store\n");
            let msg = IMPORT_FAILED_MESSAGE.as_bytes();
            out.push_str(&format!(
                "      i32.const {}\n      call $__alloc\n      local.set $dec_tmp\n",
                4 + msg.len()
            ));
            out.push_str(&format!(
                "      local.get $dec_tmp\n      i32.const {}\n      i32.store\n",
                msg.len()
            ));
            for (i, b) in msg.iter().enumerate() {
                out.push_str(&format!(
                    "      local.get $dec_tmp\n      i32.const {b}\n      i32.store8 offset={}\n",
                    4 + i
                ));
            }
            out.push_str(
                "      local.get $dec_result\n      local.get $dec_tmp\n      i32.store offset=4\n",
            );
            out.push_str("      local.get $dec_result\n      return\n");
        }
        // `(result T (list u8))`: compiled Wisp carries its strings, error messages included,
        // as bytes (a CGRF string must be UTF-8, a Wisp string needn't be). The message goes
        // in a list { len, cap, data_ptr } over its own bytes
        Type::Result(ok_ty, err_ty) if matches!(err_ty.as_ref(), Type::List(e) if matches!(e.as_ref(), Type::U8)) =>
        {
            let payload_size = std::cmp::max(type_size(ok_ty), type_size(err_ty));
            emit_alloc_const(out, "      ", 4 + payload_size);
            out.push_str("      local.set $dec_result\n");
            out.push_str("      local.get $dec_result\n      i32.const 1\n      i32.store\n");
            // a list<u8> keeps each byte in a 4-byte slot (type_size(U8))
            let msg = IMPORT_FAILED_MESSAGE.as_bytes();
            out.push_str(&format!(
                "      i32.const {}\n      call $__alloc\n      local.set $dec_tmp\n",
                msg.len() * 4
            ));
            for (i, b) in msg.iter().enumerate() {
                out.push_str(&format!(
                    "      local.get $dec_tmp\n      i32.const {b}\n      i32.store offset={}\n",
                    i * 4
                ));
            }
            // the list header, then the result's payload points at it
            out.push_str(
                "      i32.const 12\n      call $__alloc\n      local.set $dec_list_ptr\n",
            );
            out.push_str(&format!(
                "      local.get $dec_list_ptr\n      i32.const {n}\n      i32.store\n      local.get $dec_list_ptr\n      i32.const {n}\n      i32.store offset=4\n      local.get $dec_list_ptr\n      local.get $dec_tmp\n      i32.store offset=8\n",
                n = msg.len()
            ));
            out.push_str(
                "      local.get $dec_result\n      local.get $dec_list_ptr\n      i32.store offset=4\n",
            );
            out.push_str("      local.get $dec_result\n      return\n");
        }
        _ => out.push_str("      unreachable\n"),
    }
    out.push_str("    end\n");
}

/// Generate WAT to encode a single complex parameter to CGRF using the recursive encoder.
/// Uses $in_buf as the output buffer and sets $in_len to the final encoded length.
pub(crate) fn generate_import_generic_encode(out: &mut String, param: &Parameter) {
    let param_name = &param.name;
    let param_ty = &param.ty;

    out.push_str(&format!(
        "    ;; Generic CGRF encode for {:?} parameter\n",
        param_ty
    ));

    // Set up encoding: use $in_buf as $out_ptr, cursor at 16 (after header)
    out.push_str("    local.get $in_buf\n");
    out.push_str("    local.set $out_ptr\n");
    out.push_str("    i32.const 16\n");
    out.push_str("    local.set $buf_cursor\n");
    out.push_str("    i32.const 0\n");
    out.push_str("    local.set $node_idx\n");

    // Encode the parameter value
    let value_local = format!("${}", param_name);
    generate_cgrf_encode_recursive(out, param_ty, &value_local);
    // The encoder may have moved the buffer
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    local.set $in_buf\n");

    // Write CGRF header at offset 0
    out.push_str("    ;; Write CGRF header\n");
    // Magic
    out.push_str("    local.get $in_buf\n");
    out.push_str(&format!("    i32.const {}\n", CGRF_MAGIC));
    out.push_str("    i32.store\n");
    // Version
    out.push_str("    local.get $in_buf\n");
    out.push_str("    i32.const 4\n");
    out.push_str("    i32.add\n");
    out.push_str(&format!("    i32.const {}\n", CGRF_VERSION as i32));
    out.push_str("    i32.store16\n");
    // Flags
    out.push_str("    local.get $in_buf\n");
    out.push_str("    i32.const 6\n");
    out.push_str("    i32.add\n");
    out.push_str("    i32.const 0\n");
    out.push_str("    i32.store16\n");
    // Node count
    out.push_str("    local.get $in_buf\n");
    out.push_str("    i32.const 8\n");
    out.push_str("    i32.add\n");
    out.push_str("    local.get $node_idx\n");
    out.push_str("    i32.store\n");
    // Root index
    out.push_str("    local.get $in_buf\n");
    out.push_str("    i32.const 12\n");
    out.push_str("    i32.add\n");
    out.push_str("    local.get $enc_root_idx\n");
    out.push_str("    i32.store\n");

    // Set in_len from buf_cursor
    out.push_str("    local.get $buf_cursor\n");
    out.push_str("    local.set $in_len\n");
}

// =============================================================================
// Recursive CGRF encoding
// =============================================================================

/// Compute the type tag bytes for a type at compile time.
pub(crate) fn type_tag_bytes(ty: &Type) -> Vec<u8> {
    let mut bytes = vec![type_to_tag(ty)];
    match ty {
        Type::Int => contract_only(),
        Type::S32
        | Type::S64
        | Type::F32
        | Type::F64
        | Type::Str
        | Type::U8
        | Type::Bool
        | Type::U16
        | Type::U32
        | Type::U64
        | Type::Any => {}
        Type::List(inner) => bytes.extend(type_tag_bytes(inner)),
        Type::Option(inner) => bytes.extend(type_tag_bytes(inner)),
        Type::Result(ok, err) => {
            bytes.extend(type_tag_bytes(ok));
            bytes.extend(type_tag_bytes(err));
        }
        Type::Tuple(elems) => {
            let count = elems.len() as u32;
            bytes.extend(count.to_le_bytes());
            for elem in elems {
                bytes.extend(type_tag_bytes(elem));
            }
        }
        Type::Record(name) | Type::Variant(name) | Type::Resource(name) => {
            let name_len = name.len() as u32;
            bytes.extend(name_len.to_le_bytes());
            bytes.extend(name.bytes());
        }
        Type::Borrow(inner) => return type_tag_bytes(inner),
    }
    bytes
}

/// Grow the encoder's buffer ($out_ptr) to hold `$buf_cursor + more` bytes, where
/// `more` is WAT that pushes an i32. Every encoder write is at an offset from
/// $out_ptr, so the buffer can move between writes (issue #89).
pub(crate) fn generate_enc_reserve(out: &mut String, more: &str) {
    out.push_str("    local.get $out_ptr\n    local.get $buf_cursor\n");
    out.push_str(more);
    out.push_str("    i32.add\n    call $__buf_reserve\n    local.set $out_ptr\n");
}

/// `generate_enc_reserve` for a compile-time byte count.
pub(crate) fn generate_enc_reserve_const(out: &mut String, more: usize) {
    generate_enc_reserve(out, &format!("    i32.const {more}\n"));
}

/// Generate WAT to write type tag bytes at $out_ptr + $buf_cursor, advancing $buf_cursor.
pub(crate) fn generate_write_type_tag_at_cursor(out: &mut String, ty: &Type) {
    generate_write_bytes_at_cursor(out, &type_tag_bytes(ty));
}

/// Generate WAT to write constant `bytes` at $out_ptr + $buf_cursor, advancing $buf_cursor.
pub(crate) fn generate_write_bytes_at_cursor(out: &mut String, bytes: &[u8]) {
    generate_enc_reserve_const(out, bytes.len());
    for (i, byte) in bytes.iter().enumerate() {
        out.push_str("    local.get $out_ptr\n");
        out.push_str("    local.get $buf_cursor\n");
        out.push_str("    i32.add\n");
        if i > 0 {
            out.push_str(&format!("    i32.const {}\n", i));
            out.push_str("    i32.add\n");
        }
        out.push_str(&format!("    i32.const {}\n", byte));
        out.push_str("    i32.store8\n");
    }
    // Advance cursor
    out.push_str("    local.get $buf_cursor\n");
    out.push_str(&format!("    i32.const {}\n", bytes.len()));
    out.push_str("    i32.add\n");
    out.push_str("    local.set $buf_cursor\n");
}

/// Write a CGRF node header at $buf_cursor (kind, flags=0, reserved=0, payload_len=0).
/// Advances $buf_cursor by 8. Caller must patch payload_len at $enc_header_start + 4.
pub(crate) fn generate_write_node_header(out: &mut String, kind: u8) {
    generate_enc_reserve_const(out, 8);
    // Save header start position
    out.push_str("    local.get $buf_cursor\n");
    out.push_str("    local.set $enc_header_start\n");
    // kind
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    local.get $buf_cursor\n");
    out.push_str("    i32.add\n");
    out.push_str(&format!("    i32.const {}\n", kind as i32));
    out.push_str("    i32.store8\n");
    // flags = 0
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    local.get $buf_cursor\n");
    out.push_str("    i32.add\n");
    out.push_str("    i32.const 1\n");
    out.push_str("    i32.add\n");
    out.push_str("    i32.const 0\n");
    out.push_str("    i32.store8\n");
    // reserved = 0
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    local.get $buf_cursor\n");
    out.push_str("    i32.add\n");
    out.push_str("    i32.const 2\n");
    out.push_str("    i32.add\n");
    out.push_str("    i32.const 0\n");
    out.push_str("    i32.store16\n");
    // payload_len = 0 (placeholder)
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    local.get $buf_cursor\n");
    out.push_str("    i32.add\n");
    out.push_str("    i32.const 4\n");
    out.push_str("    i32.add\n");
    out.push_str("    i32.const 0\n");
    out.push_str("    i32.store\n");
    // Advance cursor past header
    out.push_str("    local.get $buf_cursor\n");
    out.push_str("    i32.const 8\n");
    out.push_str("    i32.add\n");
    out.push_str("    local.set $buf_cursor\n");
}

/// Patch the payload_len at $enc_header_start + 4 to be ($buf_cursor - $enc_header_start - 8).
pub(crate) fn generate_patch_payload_len(out: &mut String) {
    out.push_str("    local.get $out_ptr\n");
    out.push_str("    local.get $enc_header_start\n");
    out.push_str("    i32.add\n");
    out.push_str("    i32.const 4\n");
    out.push_str("    i32.add\n");
    out.push_str("    local.get $buf_cursor\n");
    out.push_str("    local.get $enc_header_start\n");
    out.push_str("    i32.sub\n");
    out.push_str("    i32.const 8\n");
    out.push_str("    i32.sub\n");
    out.push_str("    i32.store\n");
}

/// Load the inner value from a Wisp compound type at value_local + offset into $enc_tmp.
/// Handles different type sizes (i32/i64/f32/f64).
pub(crate) fn generate_load_inner_value(
    out: &mut String,
    inner_ty: &Type,
    value_local: &str,
    offset: usize,
) {
    out.push_str(&format!("    local.get {}\n", value_local));
    if offset > 0 {
        out.push_str(&format!("    i32.const {}\n", offset));
        out.push_str("    i32.add\n");
    }
    match inner_ty {
        // U64 is i64-width in wasm, same as S64 (cf. the 496/553 store/load sites).
        Type::S64 | Type::U64 => {
            out.push_str("    i64.load\n");
            out.push_str("    local.set $enc_tmp_i64\n");
        }
        Type::F32 => {
            out.push_str("    f32.load\n");
            out.push_str("    local.set $enc_tmp_f32\n");
        }
        Type::F64 => {
            out.push_str("    f64.load\n");
            out.push_str("    local.set $enc_tmp_f64\n");
        }
        _ => {
            // i32 or pointer
            out.push_str("    i32.load\n");
            out.push_str("    local.set $enc_tmp\n");
        }
    }
}

/// Get the local name for a value of a given type.
pub(crate) fn enc_local_for_type(ty: &Type) -> &'static str {
    match ty {
        Type::S64 | Type::U64 => "$enc_tmp_i64",
        Type::F32 => "$enc_tmp_f32",
        Type::F64 => "$enc_tmp_f64",
        _ => "$enc_tmp",
    }
}

/// Width of a primitive element in a packed CGRF Array node.
pub(crate) fn cgrf_array_width(ty: &Type) -> Option<usize> {
    match ty {
        Type::Bool | Type::U8 => Some(1),
        Type::U16 => Some(2),
        Type::S32 | Type::U32 | Type::F32 => Some(4),
        Type::S64 | Type::U64 | Type::F64 => Some(8),
        _ => None,
    }
}

// Dedicated scratch locals keep array processing from overwriting enclosing
// option, tuple, or non-primitive list encoder/decoder state.
pub(crate) fn generate_cgrf_array_locals(out: &mut String) {
    for name in ["array_ptr", "array_len", "array_data", "array_i"] {
        out.push_str(&format!("    (local ${name} i32)\n"));
    }
}

/// The locals `generate_cgrf_encode_recursive` works in, besides `$out_ptr` and the
/// array locals.
pub(crate) fn emit_encoder_locals(out: &mut String) {
    out.push_str("    (local $buf_cursor i32)\n");
    out.push_str("    (local $node_idx i32)\n");
    out.push_str("    (local $enc_root_idx i32)\n");
    out.push_str("    (local $enc_header_start i32)\n");
    out.push_str("    (local $enc_tmp i32)\n");
    out.push_str("    (local $enc_tmp_i64 i64)\n");
    out.push_str("    (local $enc_tmp_f32 f32)\n");
    out.push_str("    (local $enc_tmp_f64 f64)\n");
    out.push_str("    (local $enc_save_child i32)\n");
    out.push_str("    (local $enc_save_root i32)\n");
    out.push_str("    (local $enc_result_ptr i32)\n");
    out.push_str("    (local $enc_result_tag i32)\n");
    out.push_str("    (local $enc_str_ptr i32)\n");
    out.push_str("    (local $enc_tuple_header i32)\n");
    out.push_str("    (local $enc_tuple_ci_pos i32)\n");
    out.push_str("    (local $enc_list_header i32)\n");
    out.push_str("    (local $enc_list_ci_pos i32)\n");
    out.push_str("    (local $enc_list_i i32)\n");
    out.push_str("    (local $enc_list_len i32)\n");
    out.push_str("    (local $enc_list_data i32)\n");
    out.push_str("    (local $enc_list_root_idx i32)\n");
}

/// The locals `generate_cgrf_decode_recursive` works in, besides `$in_ptr` and the
/// array locals.
pub(crate) fn emit_decoder_locals(out: &mut String) {
    out.push_str("    (local $dec_node_offset i32)\n");
    out.push_str("    (local $dec_result i32)\n");
    out.push_str("    (local $dec_child_idx i32)\n");
    out.push_str("    (local $dec_scan_offset i32)\n");
    out.push_str("    (local $dec_scan_i i32)\n");
    out.push_str("    (local $dec_payload_len i32)\n");
    out.push_str("    (local $dec_tmp i32)\n");
    out.push_str("    (local $dec_opt_ptr i32)\n");
    out.push_str("    (local $dec_opt_node_offset i32)\n");
    out.push_str("    (local $dec_tuple_ptr i32)\n");
    out.push_str("    (local $dec_tuple_node_offset i32)\n");
    out.push_str("    (local $dec_list_ptr i32)\n");
    out.push_str("    (local $dec_list_data i32)\n");
    out.push_str("    (local $dec_list_len i32)\n");
    out.push_str("    (local $dec_list_i i32)\n");
    out.push_str("    (local $dec_list_node_offset i32)\n");
}

/// Primitive lists use one Array node: [element tag:u8, count:u32, packed data].
/// Granite keeps elements narrower than 32 bits in four-byte slots, so those are repacked.
pub(crate) fn generate_cgrf_encode_array(out: &mut String, elem_ty: &Type, value_local: &str) {
    let width = cgrf_array_width(elem_ty).expect("primitive array element");
    let stride = type_size(elem_ty);
    let (load, store) = match width {
        1 => ("i32.load8_u", "i32.store8"),
        2 => ("i32.load16_u", "i32.store16"),
        4 => ("i32.load", "i32.store"),
        8 => ("i64.load", "i64.store"),
        _ => unreachable!(),
    };
    out.push_str(&format!(
        "    local.get {value_local}\n    local.set $array_ptr\n"
    ));
    out.push_str(
        "    local.get $array_ptr\n    i32.load\n    local.set $array_len\n\
         local.get $array_ptr\n    i32.load offset=8\n    local.set $array_data\n\
         local.get $node_idx\n    local.set $enc_root_idx\n",
    );
    generate_write_node_header(out, CGRF_ARRAY);
    generate_write_type_tag_at_cursor(out, elem_ty);
    generate_enc_reserve(
        out,
        &format!(
            "    local.get $array_len\n    i32.const {width}\n    i32.mul\n    i32.const 4\n    i32.add\n"
        ),
    );
    out.push_str(&format!(
        r#"    local.get $out_ptr
    local.get $buf_cursor
    i32.add
    local.get $array_len
    i32.store
    local.get $buf_cursor
    i32.const 4
    i32.add
    local.set $buf_cursor
    i32.const 0
    local.set $array_i
    block $array_done
      loop $array_next
        local.get $array_i
        local.get $array_len
        i32.ge_u
        br_if $array_done
        local.get $out_ptr
        local.get $buf_cursor
        i32.add
        local.get $array_data
        local.get $array_i
        i32.const {stride}
        i32.mul
        i32.add
        {load}
        {store}
        local.get $buf_cursor
        i32.const {width}
        i32.add
        local.set $buf_cursor
        local.get $array_i
        i32.const 1
        i32.add
        local.set $array_i
        br $array_next
      end
    end
"#
    ));
    generate_patch_payload_len(out);
    out.push_str(
        "    local.get $node_idx\n    i32.const 1\n    i32.add\n    local.set $node_idx\n",
    );
}

pub(crate) fn generate_cgrf_decode_array(out: &mut String, elem_ty: &Type) {
    let width = cgrf_array_width(elem_ty).expect("primitive array element");
    let stride = type_size(elem_ty);
    let (load, store) = match width {
        1 => ("i32.load8_u", "i32.store"),
        2 => ("i32.load16_u", "i32.store"),
        4 => ("i32.load", "i32.store"),
        8 => ("i64.load", "i64.store"),
        _ => unreachable!(),
    };
    // Any nonzero byte is a true to Pack; Granite's is 1.
    let normalize = if matches!(elem_ty, Type::Bool) {
        "i32.const 0\n        i32.ne"
    } else {
        ""
    };
    out.push_str(&format!(
        r#"    local.get $in_ptr
    local.get $dec_node_offset
    i32.add
    i32.load offset=9
    local.set $array_len
    i32.const 12
    call $__alloc
    local.set $array_ptr
    local.get $array_len
    i32.const {stride}
    i32.mul
    call $__alloc
    local.set $array_data
    local.get $array_ptr
    local.get $array_len
    i32.store
    local.get $array_ptr
    local.get $array_len
    i32.store offset=4
    local.get $array_ptr
    local.get $array_data
    i32.store offset=8
    i32.const 0
    local.set $array_i
    block $array_done
      loop $array_next
        local.get $array_i
        local.get $array_len
        i32.ge_u
        br_if $array_done
        local.get $array_data
        local.get $array_i
        i32.const {stride}
        i32.mul
        i32.add
        local.get $in_ptr
        local.get $dec_node_offset
        i32.add
        local.get $array_i
        i32.const {width}
        i32.mul
        i32.add
        {load} offset=13
        {normalize}
        {store}
        local.get $array_i
        i32.const 1
        i32.add
        local.set $array_i
        br $array_next
      end
    end
    local.get $array_ptr
    local.set $dec_result
"#
    ));
}

/// Whether encoding or decoding `ty` reaches a node for which `node` holds:
/// `ty` itself or anything nested in it (a packed Array has no child nodes).
pub(crate) fn codec_reaches(ty: &Type, node: &dyn Fn(&Type) -> bool) -> bool {
    codec_reaches_through(ty, node, &mut Vec::new())
}

/// `codec_reaches`, through a record's fields too; `seen` keeps a recursive
/// record from looping.
fn codec_reaches_through(ty: &Type, node: &dyn Fn(&Type) -> bool, seen: &mut Vec<String>) -> bool {
    node(ty)
        || match ty {
            Type::List(elem) => {
                cgrf_array_width(elem).is_none() && codec_reaches_through(elem, node, seen)
            }
            Type::Option(inner) | Type::Borrow(inner) => codec_reaches_through(inner, node, seen),
            Type::Result(ok, err) => {
                codec_reaches_through(ok, node, seen) || codec_reaches_through(err, node, seen)
            }
            Type::Tuple(elems) => elems.iter().any(|e| codec_reaches_through(e, node, seen)),
            Type::Record(name) if !seen.contains(name) => {
                seen.push(name.clone());
                let fields: Vec<Type> = ENC_RECORDS.with(|t| {
                    t.borrow()
                        .get(name)
                        .map(|d| d.fields.iter().map(|f| f.ty.clone()).collect())
                        .unwrap_or_default()
                });
                fields.iter().any(|f| codec_reaches_through(f, node, seen))
            }
            _ => false,
        }
}

fn is_opt_node(ty: &Type) -> bool {
    matches!(ty, Type::Option(_) | Type::Result(_, _))
}

fn is_list_node(ty: &Type) -> bool {
    matches!(ty, Type::List(elem) if cgrf_array_width(elem).is_none())
}

/// The codec's per-arm locals are shared by every level of a nested value, so an
/// arm whose child can reach the same arm keeps its locals on the codec stack
/// (`$enc_tuple_sp`) while the child is encoded or decoded. The stack is as deep
/// as the type is nested.
pub(crate) fn emit_codec_push(out: &mut String, locals: &[&str]) {
    for (i, l) in locals.iter().enumerate() {
        out.push_str(&format!(
            "    global.get $enc_tuple_sp\n    local.get ${l}\n    i32.store offset={}\n",
            4 * i
        ));
    }
    out.push_str(&format!(
        "    global.get $enc_tuple_sp\n    i32.const {}\n    i32.add\n    global.set $enc_tuple_sp\n",
        4 * locals.len()
    ));
}

pub(crate) fn emit_codec_pop(out: &mut String, locals: &[&str]) {
    out.push_str(&format!(
        "    global.get $enc_tuple_sp\n    i32.const {}\n    i32.sub\n    global.set $enc_tuple_sp\n",
        4 * locals.len()
    ));
    for (i, l) in locals.iter().enumerate() {
        out.push_str(&format!(
            "    global.get $enc_tuple_sp\n    i32.load offset={}\n    local.set ${l}\n",
            4 * i
        ));
    }
}

/// The list encoder's locals.
const ENC_LIST_LOCALS: [&str; 6] = [
    "enc_list_header",
    "enc_list_ci_pos",
    "enc_list_i",
    "enc_list_len",
    "enc_list_data",
    "enc_list_root_idx",
];
/// The list decoder's locals.
const DEC_LIST_LOCALS: [&str; 5] = [
    "dec_list_ptr",
    "dec_list_data",
    "dec_list_len",
    "dec_list_i",
    "dec_list_node_offset",
];
const DEC_TUPLE_LOCALS: [&str; 2] = ["dec_tuple_ptr", "dec_tuple_node_offset"];
/// An import wrapper's own argument tuple, kept across a tuple or record argument's encoding.
const IMPORT_TUPLE_LOCALS: [&str; 3] = ["enc_tuple_header", "enc_tuple_ci_pos", "enc_save_root"];
/// Option and result decoding share this local.
const DEC_OPT_LOCALS: [&str; 1] = ["dec_opt_ptr"];

/// Recursively encode a Wisp value as CGRF nodes using the wrapper's encoder
/// and array scratch locals. Advances $buf_cursor and $node_idx and leaves the
/// encoded subtree's root index in $enc_root_idx.
pub(crate) fn generate_cgrf_encode_recursive(out: &mut String, ty: &Type, value_local: &str) {
    match ty {
        Type::Int => contract_only(),
        Type::List(elem_ty) if cgrf_array_width(elem_ty).is_some() => {
            generate_cgrf_encode_array(out, elem_ty, value_local);
        }
        Type::S32
        | Type::U8
        | Type::Bool
        | Type::U16
        | Type::U32
        | Type::S64
        | Type::U64
        | Type::F32
        | Type::F64 => {
            let (kind, payload_size, store_instr) = match ty {
                Type::S32 => (CGRF_S32, 4, "i32.store"),
                Type::U8 => (CGRF_U8, 1, "i32.store8"),
                Type::Bool => (CGRF_BOOL, 1, "i32.store8"),
                Type::U16 => (CGRF_U16, 2, "i32.store16"),
                Type::U32 => (CGRF_U32, 4, "i32.store"),
                Type::S64 => (CGRF_S64, 8, "i64.store"),
                Type::U64 => (CGRF_U64, 8, "i64.store"),
                Type::F32 => (CGRF_F32, 4, "f32.store"),
                Type::F64 => (CGRF_F64, 8, "f64.store"),
                _ => unreachable!(),
            };
            out.push_str(&format!("    ;; encode {:?}\n", ty));
            out.push_str("    local.get $node_idx\n");
            out.push_str("    local.set $enc_root_idx\n");
            generate_write_node_header(out, kind);
            generate_enc_reserve_const(out, payload_size);
            // Write payload
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.add\n");
            out.push_str(&format!("    local.get {}\n", value_local));
            out.push_str(&format!("    {}\n", store_instr));
            // Advance cursor BEFORE patching payload_len
            out.push_str("    local.get $buf_cursor\n");
            out.push_str(&format!("    i32.const {}\n", payload_size));
            out.push_str("    i32.add\n");
            out.push_str("    local.set $buf_cursor\n");
            // Patch payload_len (now cursor is correctly positioned)
            generate_patch_payload_len(out);
            // Increment node_idx
            out.push_str("    local.get $node_idx\n");
            out.push_str("    i32.const 1\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $node_idx\n");
        }
        Type::Str => {
            out.push_str("    ;; encode string\n");
            out.push_str("    local.get $node_idx\n");
            out.push_str("    local.set $enc_root_idx\n");
            generate_write_node_header(out, CGRF_STRING);
            // Save string pointer (value_local may be $enc_tmp, overwritten below). Its own
            // local: a result around it still needs $enc_result_ptr.
            out.push_str(&format!("    local.get {}\n", value_local));
            out.push_str("    local.set $enc_str_ptr\n");
            // Read string length
            out.push_str("    local.get $enc_str_ptr\n");
            out.push_str("    i32.load\n");
            out.push_str("    local.set $enc_tmp\n");
            generate_enc_reserve(
                out,
                "    local.get $enc_tmp\n    i32.const 4\n    i32.add\n",
            );
            // Write length to payload
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.get $enc_tmp\n");
            out.push_str("    i32.store\n");
            // Copy string data (use saved pointer, not value_local which may have been overwritten)
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n"); // dest
            out.push_str("    local.get $enc_str_ptr\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n"); // src
            out.push_str("    local.get $enc_tmp\n"); // len
            out.push_str("    memory.copy\n");
            // Advance cursor past payload
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    local.get $enc_tmp\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $buf_cursor\n");
            // Patch payload_len
            generate_patch_payload_len(out);
            // Increment node_idx
            out.push_str("    local.get $node_idx\n");
            out.push_str("    i32.const 1\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $node_idx\n");
        }
        Type::Option(inner_ty) => {
            // Option: [tag:i32 (0=none, 1=some), payload:T at +4]
            // CGRF: if Some, encode child first, then option node (depth-first)
            // Option payload: type_tag + presence:u8 + optional child_index:u32
            out.push_str("    ;; encode option\n");
            out.push_str(&format!("    local.get {}\n", value_local));
            out.push_str("    i32.load\n"); // tag: 0=none, 1=some
            out.push_str("    (if\n");
            out.push_str("      (then\n");
            out.push_str("        ;; Some: encode child first\n");
            generate_load_inner_value(out, inner_ty, value_local, 4);
            let child_local = enc_local_for_type(inner_ty);
            generate_cgrf_encode_recursive(out, inner_ty, child_local);
            // Save child's node index
            out.push_str("        local.get $enc_root_idx\n");
            out.push_str("        local.set $enc_save_child\n");
            // Now write the option node
            out.push_str("        local.get $node_idx\n");
            out.push_str("        local.set $enc_root_idx\n");
            generate_write_node_header(out, CGRF_OPTION);
            // Write type tag
            generate_write_type_tag_at_cursor(out, inner_ty);
            generate_enc_reserve_const(out, 5);
            // Write presence = 1
            out.push_str("        local.get $out_ptr\n");
            out.push_str("        local.get $buf_cursor\n");
            out.push_str("        i32.add\n");
            out.push_str("        i32.const 1\n");
            out.push_str("        i32.store8\n");
            out.push_str("        local.get $buf_cursor\n");
            out.push_str("        i32.const 1\n");
            out.push_str("        i32.add\n");
            out.push_str("        local.set $buf_cursor\n");
            // Write child index
            out.push_str("        local.get $out_ptr\n");
            out.push_str("        local.get $buf_cursor\n");
            out.push_str("        i32.add\n");
            out.push_str("        local.get $enc_save_child\n");
            out.push_str("        i32.store\n");
            out.push_str("        local.get $buf_cursor\n");
            out.push_str("        i32.const 4\n");
            out.push_str("        i32.add\n");
            out.push_str("        local.set $buf_cursor\n");
            // Patch payload_len
            generate_patch_payload_len(out);
            // Increment node_idx
            out.push_str("        local.get $node_idx\n");
            out.push_str("        i32.const 1\n");
            out.push_str("        i32.add\n");
            out.push_str("        local.set $node_idx\n");
            out.push_str("      )\n");
            out.push_str("      (else\n");
            out.push_str("        ;; None: write option node only\n");
            out.push_str("        local.get $node_idx\n");
            out.push_str("        local.set $enc_root_idx\n");
            generate_write_node_header(out, CGRF_OPTION);
            generate_write_type_tag_at_cursor(out, inner_ty);
            generate_enc_reserve_const(out, 1);
            // Write presence = 0
            out.push_str("        local.get $out_ptr\n");
            out.push_str("        local.get $buf_cursor\n");
            out.push_str("        i32.add\n");
            out.push_str("        i32.const 0\n");
            out.push_str("        i32.store8\n");
            out.push_str("        local.get $buf_cursor\n");
            out.push_str("        i32.const 1\n");
            out.push_str("        i32.add\n");
            out.push_str("        local.set $buf_cursor\n");
            // Patch payload_len
            generate_patch_payload_len(out);
            // Increment node_idx
            out.push_str("        local.get $node_idx\n");
            out.push_str("        i32.const 1\n");
            out.push_str("        i32.add\n");
            out.push_str("        local.set $node_idx\n");
            out.push_str("      )\n");
            out.push_str("    )\n");
        }
        Type::Result(ok_ty, err_ty) => {
            // Result: [tag:i32 (0=ok, 1=err), payload:max(T,E) at +4]
            // CGRF: encode payload child first, then result node
            // Result payload: ok_type_tag + err_type_tag + tag:u32 + has_payload:u8 + child_index:u32
            out.push_str("    ;; encode result\n");
            // Save result pointer before encoding payload (encoding may clobber value_local)
            out.push_str(&format!("    local.get {}\n", value_local));
            out.push_str("    local.set $enc_result_ptr\n");
            // Encode payload child first
            out.push_str("    local.get $enc_result_ptr\n");
            out.push_str("    i32.load\n"); // tag: 0=ok, 1=err
            out.push_str("    (if\n");
            out.push_str("      (then\n");
            out.push_str("        ;; Err branch: encode err value\n");
            generate_load_inner_value(out, err_ty, "$enc_result_ptr", 4);
            let err_local = enc_local_for_type(err_ty);
            generate_cgrf_encode_recursive(out, err_ty, err_local);
            // The tag, set after the child: a result inside it reuses these locals
            out.push_str("        i32.const 1\n        local.set $enc_result_tag\n");
            out.push_str("      )\n");
            out.push_str("      (else\n");
            out.push_str("        ;; Ok branch: encode ok value\n");
            generate_load_inner_value(out, ok_ty, "$enc_result_ptr", 4);
            let ok_local = enc_local_for_type(ok_ty);
            generate_cgrf_encode_recursive(out, ok_ty, ok_local);
            out.push_str("        i32.const 0\n        local.set $enc_result_tag\n");
            out.push_str("      )\n");
            out.push_str("    )\n");
            // Save child index
            out.push_str("    local.get $enc_root_idx\n");
            out.push_str("    local.set $enc_save_child\n");
            // Write result node
            out.push_str("    local.get $node_idx\n");
            out.push_str("    local.set $enc_root_idx\n");
            generate_write_node_header(out, CGRF_RESULT);
            // Write ok_type tag
            generate_write_type_tag_at_cursor(out, ok_ty);
            // Write err_type tag
            generate_write_type_tag_at_cursor(out, err_ty);
            generate_enc_reserve_const(out, 9);
            // Write tag (0=ok, 1=err)
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.get $enc_result_tag\n");
            out.push_str("    i32.store\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $buf_cursor\n");
            // Write has_payload = 1
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 1\n");
            out.push_str("    i32.store8\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.const 1\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $buf_cursor\n");
            // Write child index
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.get $enc_save_child\n");
            out.push_str("    i32.store\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $buf_cursor\n");
            // Patch payload_len
            generate_patch_payload_len(out);
            // Increment node_idx
            out.push_str("    local.get $node_idx\n");
            out.push_str("    i32.const 1\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $node_idx\n");
        }
        Type::Tuple(elem_types) => {
            // Tuple in-memory: [field0, field1, ...] at value_local (contiguous heap)
            // Strategy: write tuple node header first, reserve space for payload,
            // then encode children. Each child's node index is written back into
            // the child_indices array.
            //
            // Uses a memory-based stack ($enc_tuple_sp) to save/restore
            // $enc_tuple_header, $enc_tuple_ci_pos, and $enc_save_root so that
            // nested Tuple encoding works correctly at arbitrary depth.
            out.push_str("    ;; encode tuple\n");
            let n = elem_types.len();

            // Save this tuple's node index and preserve it across child encoding
            out.push_str("    local.get $node_idx\n");
            out.push_str("    local.set $enc_root_idx\n");
            out.push_str("    local.get $enc_root_idx\n");
            out.push_str("    local.set $enc_save_root\n");
            // Increment node_idx for the tuple node itself
            out.push_str("    local.get $node_idx\n");
            out.push_str("    i32.const 1\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $node_idx\n");

            // Write tuple node header (saves $enc_header_start)
            generate_write_node_header(out, CGRF_TUPLE);
            // Save header start for later payload_len patching
            out.push_str("    local.get $enc_header_start\n");
            out.push_str("    local.set $enc_tuple_header\n");
            generate_enc_reserve_const(out, 4 + 4 * n);

            // Write child_count
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.add\n");
            out.push_str(&format!("    i32.const {}\n", n));
            out.push_str("    i32.store\n");

            // Save position of child_indices array
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $enc_tuple_ci_pos\n");

            // Advance cursor past child_count + child_indices slots
            out.push_str("    local.get $buf_cursor\n");
            out.push_str(&format!("    i32.const {}\n", 4 + 4 * n));
            out.push_str("    i32.add\n");
            out.push_str("    local.set $buf_cursor\n");

            // Push tuple encoder state onto memory stack (16 bytes per frame)
            // [enc_tuple_header, enc_tuple_ci_pos, enc_save_root, tuple_val]
            out.push_str("    ;; push tuple encoder state\n");
            out.push_str("    global.get $enc_tuple_sp\n");
            out.push_str("    local.get $enc_tuple_header\n");
            out.push_str("    i32.store\n");
            out.push_str("    global.get $enc_tuple_sp\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.get $enc_tuple_ci_pos\n");
            out.push_str("    i32.store\n");
            out.push_str("    global.get $enc_tuple_sp\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.get $enc_save_root\n");
            out.push_str("    i32.store\n");
            // Save the tuple value pointer so we can reload it after each element
            out.push_str("    global.get $enc_tuple_sp\n");
            out.push_str("    i32.const 12\n");
            out.push_str("    i32.add\n");
            out.push_str(&format!("    local.get {}\n", value_local));
            out.push_str("    i32.store\n");
            out.push_str("    global.get $enc_tuple_sp\n");
            out.push_str("    i32.const 16\n");
            out.push_str("    i32.add\n");
            out.push_str("    global.set $enc_tuple_sp\n");

            // Encode each child element
            let mut field_offset = 0;
            for (i, elem_ty) in elem_types.iter().enumerate() {
                out.push_str(&format!("    ;; encode tuple element {}\n", i));
                generate_load_inner_value(out, elem_ty, value_local, field_offset);
                let child_local = enc_local_for_type(elem_ty);
                generate_cgrf_encode_recursive(out, elem_ty, child_local);

                // Restore tuple encoder state from stack (peek, not pop)
                out.push_str("    ;; restore tuple encoder state\n");
                out.push_str("    global.get $enc_tuple_sp\n");
                out.push_str("    i32.const 16\n");
                out.push_str("    i32.sub\n");
                out.push_str("    i32.load\n");
                out.push_str("    local.set $enc_tuple_header\n");
                out.push_str("    global.get $enc_tuple_sp\n");
                out.push_str("    i32.const 12\n");
                out.push_str("    i32.sub\n");
                out.push_str("    i32.load\n");
                out.push_str("    local.set $enc_tuple_ci_pos\n");
                out.push_str("    global.get $enc_tuple_sp\n");
                out.push_str("    i32.const 8\n");
                out.push_str("    i32.sub\n");
                out.push_str("    i32.load\n");
                out.push_str("    local.set $enc_save_root\n");
                // Restore the tuple value pointer
                out.push_str("    global.get $enc_tuple_sp\n");
                out.push_str("    i32.const 4\n");
                out.push_str("    i32.sub\n");
                out.push_str("    i32.load\n");
                out.push_str(&format!("    local.set {}\n", value_local));

                // Write child's node index to child_indices[i]
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    local.get $enc_tuple_ci_pos\n");
                out.push_str("    i32.add\n");
                if i > 0 {
                    out.push_str(&format!("    i32.const {}\n", i * 4));
                    out.push_str("    i32.add\n");
                }
                out.push_str("    local.get $enc_root_idx\n");
                out.push_str("    i32.store\n");
                field_offset += type_size(elem_ty);
            }

            // Pop tuple encoder state from stack
            out.push_str("    ;; pop tuple encoder state\n");
            out.push_str("    global.get $enc_tuple_sp\n");
            out.push_str("    i32.const 16\n");
            out.push_str("    i32.sub\n");
            out.push_str("    global.set $enc_tuple_sp\n");

            // Patch tuple node's payload_len (only the tuple's own data, not children)
            // payload = child_count(4) + N * child_index(4)
            let tuple_payload_len = 4 + 4 * n;
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $enc_tuple_header\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str(&format!("    i32.const {}\n", tuple_payload_len));
            out.push_str("    i32.store\n");

            // Restore $enc_root_idx to the tuple's node index (saved before child encoding)
            out.push_str("    local.get $enc_save_root\n");
            out.push_str("    local.set $enc_root_idx\n");
        }
        Type::List(elem_ty) => {
            // List in-memory: [len:i32, cap:i32, data_ptr:i32] at value_local
            // Strategy: write list node header first, reserve space for type_tag +
            // count + child_indices, then loop encoding each element.
            // Uses $enc_list_* locals which are NOT overwritten by Tuple encoding.
            out.push_str("    ;; encode list\n");

            let elem_size = type_size(elem_ty);

            // Read list length
            out.push_str(&format!("    local.get {}\n", value_local));
            out.push_str("    i32.load\n");
            out.push_str("    local.set $enc_list_len\n");

            // Read data pointer (at value_local + 8)
            out.push_str(&format!("    local.get {}\n", value_local));
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.load\n");
            out.push_str("    local.set $enc_list_data\n");

            // Save this list's node index
            out.push_str("    local.get $node_idx\n");
            out.push_str("    local.set $enc_root_idx\n");
            out.push_str("    local.get $enc_root_idx\n");
            out.push_str("    local.set $enc_list_root_idx\n");

            // Increment node_idx for the list node itself
            out.push_str("    local.get $node_idx\n");
            out.push_str("    i32.const 1\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $node_idx\n");

            // Write list node header
            generate_write_node_header(out, CGRF_LIST);
            out.push_str("    local.get $enc_header_start\n");
            out.push_str("    local.set $enc_list_header\n");

            // Write type tag
            generate_write_type_tag_at_cursor(out, elem_ty);
            generate_enc_reserve(
                out,
                "    local.get $enc_list_len\n    i32.const 4\n    i32.mul\n    i32.const 4\n    i32.add\n",
            );

            // Write count
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.get $enc_list_len\n");
            out.push_str("    i32.store\n");

            // Save position of child_indices array
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $enc_list_ci_pos\n");

            // Advance cursor past count + child_indices slots (4 + 4 * len)
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.get $enc_list_len\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.mul\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $buf_cursor\n");

            // Initialize loop counter
            out.push_str("    i32.const 0\n");
            out.push_str("    local.set $enc_list_i\n");

            // Loop: encode each element
            out.push_str("    block $list_break\n");
            out.push_str("      loop $list_loop\n");
            out.push_str("        local.get $enc_list_i\n");
            out.push_str("        local.get $enc_list_len\n");
            out.push_str("        i32.ge_u\n");
            out.push_str("        br_if $list_break\n");

            // Load element value from data array
            out.push_str("        local.get $enc_list_data\n");
            out.push_str("        local.get $enc_list_i\n");
            if elem_size > 1 {
                out.push_str(&format!("        i32.const {}\n", elem_size));
                out.push_str("        i32.mul\n");
            }
            out.push_str("        i32.add\n");
            // Load based on element type
            match elem_ty.as_ref() {
                Type::S64 => {
                    out.push_str("        i64.load\n");
                    out.push_str("        local.set $enc_tmp_i64\n");
                }
                Type::F32 => {
                    out.push_str("        f32.load\n");
                    out.push_str("        local.set $enc_tmp_f32\n");
                }
                Type::F64 => {
                    out.push_str("        f64.load\n");
                    out.push_str("        local.set $enc_tmp_f64\n");
                }
                _ => {
                    // i32, u8, pointers — all stored as i32 in Wisp memory
                    out.push_str("        i32.load\n");
                    out.push_str("        local.set $enc_tmp\n");
                }
            }

            let child_local = enc_local_for_type(elem_ty);
            let save = codec_reaches(elem_ty, &is_list_node);
            if save {
                emit_codec_push(out, &ENC_LIST_LOCALS);
            }
            generate_cgrf_encode_recursive(out, elem_ty, child_local);
            if save {
                emit_codec_pop(out, &ENC_LIST_LOCALS);
            }

            // Write child's node index to child_indices[$enc_list_i]
            out.push_str("        local.get $out_ptr\n");
            out.push_str("        local.get $enc_list_ci_pos\n");
            out.push_str("        local.get $enc_list_i\n");
            out.push_str("        i32.const 4\n");
            out.push_str("        i32.mul\n");
            out.push_str("        i32.add\n");
            out.push_str("        i32.add\n");
            out.push_str("        local.get $enc_root_idx\n");
            out.push_str("        i32.store\n");

            // Increment loop counter
            out.push_str("        local.get $enc_list_i\n");
            out.push_str("        i32.const 1\n");
            out.push_str("        i32.add\n");
            out.push_str("        local.set $enc_list_i\n");
            out.push_str("        br $list_loop\n");
            out.push_str("      end\n");
            out.push_str("    end\n");

            // Patch list node's payload_len (only the list's own data, not children)
            // payload = type_tag + count(4) + len * child_index(4)
            let tag_size = type_tag_size(elem_ty);
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $enc_list_header\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str(&format!("    i32.const {}\n", tag_size + 4));
            out.push_str("    local.get $enc_list_len\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.mul\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.store\n");

            // Restore $enc_root_idx to the list's node index
            out.push_str("    local.get $enc_list_root_idx\n");
            out.push_str("    local.set $enc_root_idx\n");
        }
        Type::Record(rec_name) => {
            // Record in memory: its fields contiguous at value_local, as a tuple's.
            // CGRF payload: [name_len][name][count][count x (field_len, field)]
            // [count child indices]. Written like a tuple, the node before its
            // children, on the tuple encoder's stack of saved state.
            let fields: Vec<(String, Type)> = ENC_RECORDS.with(|t| {
                t.borrow()
                    .get(rec_name)
                    .map(|d| {
                        d.fields
                            .iter()
                            .map(|f| (f.name.clone(), f.ty.clone()))
                            .collect()
                    })
                    .unwrap_or_default()
            });
            let n = fields.len();
            let mut prefix = Vec::new();
            prefix.extend((rec_name.len() as u32).to_le_bytes());
            prefix.extend(rec_name.bytes());
            prefix.extend((n as u32).to_le_bytes());
            for (fname, _) in &fields {
                prefix.extend((fname.len() as u32).to_le_bytes());
                prefix.extend(fname.bytes());
            }
            let payload_len = prefix.len() + 4 * n;
            out.push_str(&format!("    ;; encode record {}\n", rec_name));

            out.push_str("    local.get $node_idx\n");
            out.push_str("    local.set $enc_root_idx\n");
            out.push_str("    local.get $enc_root_idx\n");
            out.push_str("    local.set $enc_save_root\n");
            out.push_str("    local.get $node_idx\n");
            out.push_str("    i32.const 1\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $node_idx\n");

            generate_write_node_header(out, CGRF_RECORD);
            out.push_str("    local.get $enc_header_start\n");
            out.push_str("    local.set $enc_tuple_header\n");
            generate_write_bytes_at_cursor(out, &prefix);
            // the child indices, filled in as each field is encoded
            generate_enc_reserve_const(out, 4 * n);
            out.push_str("    local.get $buf_cursor\n");
            out.push_str("    local.set $enc_tuple_ci_pos\n");
            out.push_str("    local.get $buf_cursor\n");
            out.push_str(&format!("    i32.const {}\n", 4 * n));
            out.push_str("    i32.add\n");
            out.push_str("    local.set $buf_cursor\n");

            // push [header, child indices position, node index, record pointer]
            out.push_str("    ;; push record encoder state\n");
            for (k, local) in [
                "$enc_tuple_header",
                "$enc_tuple_ci_pos",
                "$enc_save_root",
                value_local,
            ]
            .iter()
            .enumerate()
            {
                out.push_str("    global.get $enc_tuple_sp\n");
                if k > 0 {
                    out.push_str(&format!("    i32.const {}\n    i32.add\n", 4 * k));
                }
                out.push_str(&format!("    local.get {}\n    i32.store\n", local));
            }
            out.push_str("    global.get $enc_tuple_sp\n    i32.const 16\n    i32.add\n    global.set $enc_tuple_sp\n");

            let mut field_offset = 0;
            for (i, (fname, fty)) in fields.iter().enumerate() {
                out.push_str(&format!("    ;; encode field {} '{}'\n", i, fname));
                generate_load_inner_value(out, fty, value_local, field_offset);
                generate_cgrf_encode_recursive(out, fty, enc_local_for_type(fty));
                // peek the saved state back
                for (k, local) in [
                    "$enc_tuple_header",
                    "$enc_tuple_ci_pos",
                    "$enc_save_root",
                    value_local,
                ]
                .iter()
                .enumerate()
                {
                    out.push_str(&format!("    global.get $enc_tuple_sp\n    i32.const {}\n    i32.sub\n    i32.load\n    local.set {}\n", 16 - 4 * k, local));
                }
                out.push_str("    local.get $out_ptr\n");
                out.push_str("    local.get $enc_tuple_ci_pos\n");
                out.push_str("    i32.add\n");
                if i > 0 {
                    out.push_str(&format!("    i32.const {}\n    i32.add\n", 4 * i));
                }
                out.push_str("    local.get $enc_root_idx\n");
                out.push_str("    i32.store\n");
                field_offset += type_size(fty);
            }

            out.push_str("    ;; pop record encoder state\n");
            out.push_str("    global.get $enc_tuple_sp\n    i32.const 16\n    i32.sub\n    global.set $enc_tuple_sp\n");
            // the record node's own payload length
            out.push_str("    local.get $out_ptr\n");
            out.push_str("    local.get $enc_tuple_header\n");
            out.push_str("    i32.add\n");
            out.push_str(&format!("    i32.const {}\n", payload_len));
            out.push_str("    i32.store offset=4\n");
            out.push_str("    local.get $enc_save_root\n");
            out.push_str("    local.set $enc_root_idx\n");
        }
        Type::Variant(name) => super::cgrf_variant::emit_encode_call(out, name, value_local),
        Type::Any | Type::Resource(_) | Type::Borrow(_) => {
            unreachable!("codec_levels refuses {ty:?}")
        }
    }
}

// =============================================================================
// Recursive CGRF decoding
// =============================================================================

/// Generate WAT to scan from offset 16 to find node at index $dec_child_idx.
/// After execution, $dec_node_offset holds the byte offset of the target node.
///
/// Required locals: $dec_child_idx, $dec_node_offset, $dec_scan_offset,
///   $dec_scan_i, $dec_payload_len
pub(crate) fn generate_dec_find_node_by_index(out: &mut String) {
    out.push_str("    ;; Find node at index $dec_child_idx\n");
    out.push_str("    i32.const 16\n");
    out.push_str("    local.set $dec_scan_offset\n");
    out.push_str("    i32.const 0\n");
    out.push_str("    local.set $dec_scan_i\n");
    out.push_str("    (block $dec_found\n");
    out.push_str("      (loop $dec_scan\n");
    out.push_str("        local.get $dec_scan_i\n");
    out.push_str("        local.get $dec_child_idx\n");
    out.push_str("        i32.ge_u\n");
    out.push_str("        br_if $dec_found\n");
    // Read payload_len at scan_offset + 4
    out.push_str("        local.get $in_ptr\n");
    out.push_str("        local.get $dec_scan_offset\n");
    out.push_str("        i32.add\n");
    out.push_str("        i32.const 4\n");
    out.push_str("        i32.add\n");
    out.push_str("        i32.load\n");
    out.push_str("        local.set $dec_payload_len\n");
    // Advance: scan_offset += 8 + payload_len
    out.push_str("        local.get $dec_scan_offset\n");
    out.push_str("        i32.const 8\n");
    out.push_str("        i32.add\n");
    out.push_str("        local.get $dec_payload_len\n");
    out.push_str("        i32.add\n");
    out.push_str("        local.set $dec_scan_offset\n");
    // scan_i++
    out.push_str("        local.get $dec_scan_i\n");
    out.push_str("        i32.const 1\n");
    out.push_str("        i32.add\n");
    out.push_str("        local.set $dec_scan_i\n");
    out.push_str("        br $dec_scan\n");
    out.push_str("      )\n");
    out.push_str("    )\n");
    out.push_str("    local.get $dec_scan_offset\n");
    out.push_str("    local.set $dec_node_offset\n");
}

/// Recursively decode a CGRF node into a Wisp in-memory value.
///
/// Required locals in the wrapper function:
///   $in_ptr, $dec_node_offset, $dec_result (i32),
///   $dec_child_idx, $dec_scan_offset, $dec_scan_i, $dec_payload_len,
///   $dec_tmp, $dec_opt_ptr, $dec_opt_node_offset,
///   $dec_list_ptr, $dec_list_data, $dec_list_len, $dec_list_i,
///   $dec_list_node_offset
///
/// Input: $dec_node_offset = byte offset of the node in the CGRF buffer
/// Output: $dec_result = decoded value (i32 pointer or scalar)
pub(crate) fn generate_cgrf_decode_recursive(out: &mut String, ty: &Type) {
    match ty {
        Type::Int => contract_only(),
        Type::List(elem_ty) if cgrf_array_width(elem_ty).is_some() => {
            generate_cgrf_decode_array(out, elem_ty);
        }
        Type::S32 => {
            out.push_str("    ;; decode s32\n");
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.load\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::U8 => {
            out.push_str("    ;; decode u8\n");
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.load8_u\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::Bool => {
            out.push_str("    ;; decode bool (1-byte payload, 0/1)\n");
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.load8_u\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::U16 => {
            out.push_str("    ;; decode u16 (2-byte payload)\n");
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.load16_u\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::U32 => {
            out.push_str("    ;; decode u32 (4-byte payload)\n");
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.load\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::U64 => {
            // Mirrors S64: load the i64 payload, truncate to i32 in $dec_result
            // (the typed-wrapper decode's existing simplification; raw-CGRF
            // capabilities bridge u64 losslessly via unmarshal instead).
            out.push_str("    ;; decode u64 (store on heap as i64)\n");
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    i64.load\n");
            out.push_str("    i32.wrap_i64\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::S64 => {
            // For S64 params, store the i64 value in a temp location on the heap
            // and return a pointer. This is a simplification; full support would
            // need a separate $dec_result_i64 local.
            out.push_str("    ;; decode s64 (store on heap as i64)\n");
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    i64.load\n");
            // For now just truncate to i32 — proper i64 support needs separate local
            out.push_str("    i32.wrap_i64\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::F32 => {
            out.push_str("    ;; decode f32\n");
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    f32.load\n");
            out.push_str("    i32.reinterpret_f32\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::F64 => {
            out.push_str("    ;; decode f64\n");
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    f64.load\n");
            // Truncate for i32 result — proper f64 support needs separate local
            out.push_str("    i64.reinterpret_f64\n");
            out.push_str("    i32.wrap_i64\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::Str => {
            out.push_str("    ;; decode string\n");
            // Read string length from payload (at node + 8)
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.load\n");
            out.push_str("    local.set $dec_tmp\n"); // string length

            // Allocate wisp string: 4 + length
            out.push_str("    i32.const 4\n");
            out.push_str("    local.get $dec_tmp\n");
            out.push_str("    i32.add\n");
            out.push_str("    call $__alloc\n");
            out.push_str("    local.set $dec_result\n");

            // Copy string data: src = in_ptr + node + 12, dest = result + 4
            out.push_str("    local.get $dec_result\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n"); // dest
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 12\n");
            out.push_str("    i32.add\n"); // src: node + 8 (header) + 4 (len prefix)
            out.push_str("    local.get $dec_tmp\n"); // len
            out.push_str("    memory.copy\n");

            // Then the length, once the bytes are read: a caller may place the input
            // just below the heap, where a new block can lie over the end of it.
            out.push_str("    local.get $dec_result\n");
            out.push_str("    local.get $dec_tmp\n");
            out.push_str("    i32.store\n");
        }
        Type::Option(inner_ty) => {
            let tag_size = type_tag_size(inner_ty);
            let presence_offset = 8 + tag_size;
            let child_idx_offset = presence_offset + 1;

            // Allocate option struct: [tag:i32, payload:T]
            let inner_size = type_size(inner_ty);
            let opt_size = 4 + inner_size;
            out.push_str("    ;; decode option\n");
            emit_alloc_const(out, "    ", opt_size);
            out.push_str("    local.set $dec_opt_ptr\n");

            // Save option node offset for reading child_index
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    local.set $dec_opt_node_offset\n");

            // Read presence byte
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str(&format!("    i32.const {}\n", presence_offset));
            out.push_str("    i32.add\n");
            out.push_str("    i32.load8_u\n");

            out.push_str("    (if\n");
            out.push_str("      (then\n");
            // Some: tag = 1
            out.push_str("        local.get $dec_opt_ptr\n");
            out.push_str("        i32.const 1\n");
            out.push_str("        i32.store\n");

            // Read child_index
            out.push_str("        local.get $in_ptr\n");
            out.push_str("        local.get $dec_opt_node_offset\n");
            out.push_str("        i32.add\n");
            out.push_str(&format!("        i32.const {}\n", child_idx_offset));
            out.push_str("        i32.add\n");
            out.push_str("        i32.load\n");
            out.push_str("        local.set $dec_child_idx\n");

            // Find child node → $dec_node_offset
            generate_dec_find_node_by_index(out);

            // Recursively decode child
            let save = codec_reaches(inner_ty, &is_opt_node);
            if save {
                emit_codec_push(out, &DEC_OPT_LOCALS);
            }
            generate_cgrf_decode_recursive(out, inner_ty);
            if save {
                emit_codec_pop(out, &DEC_OPT_LOCALS);
            }

            // Store decoded value at $dec_opt_ptr + 4 (a 64-bit one at its own width)
            emit_store_payload(out, inner_ty, "$dec_opt_ptr", 4);

            out.push_str("      )\n");
            out.push_str("      (else\n");
            // None: tag = 0
            out.push_str("        local.get $dec_opt_ptr\n");
            out.push_str("        i32.const 0\n");
            out.push_str("        i32.store\n");
            out.push_str("      )\n");
            out.push_str("    )\n");

            // Result = option pointer
            out.push_str("    local.get $dec_opt_ptr\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::List(elem_ty) => {
            let tag_size = type_tag_size(elem_ty);
            let count_offset = 8 + tag_size;
            let child_indices_offset = count_offset + 4;
            let elem_size = type_size(elem_ty);

            out.push_str("    ;; decode list\n");

            // Save list node offset
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    local.set $dec_list_node_offset\n");

            // Read count
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str(&format!("    i32.const {}\n", count_offset));
            out.push_str("    i32.add\n");
            out.push_str("    i32.load\n");
            out.push_str("    local.set $dec_list_len\n");

            // Allocate list struct (12 bytes: len, cap, data_ptr)
            emit_alloc_const(out, "    ", 12);
            out.push_str("    local.set $dec_list_ptr\n");

            // Set len
            out.push_str("    local.get $dec_list_ptr\n");
            out.push_str("    local.get $dec_list_len\n");
            out.push_str("    i32.store\n");

            // Set cap = len
            out.push_str("    local.get $dec_list_ptr\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.get $dec_list_len\n");
            out.push_str("    i32.store\n");

            // Allocate data array: elem_size * len
            out.push_str(&format!("    i32.const {}\n", elem_size));
            out.push_str("    local.get $dec_list_len\n");
            out.push_str("    i32.mul\n");
            out.push_str("    call $__alloc\n");
            out.push_str("    local.set $dec_list_data\n");

            // Set data_ptr
            out.push_str("    local.get $dec_list_ptr\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.get $dec_list_data\n");
            out.push_str("    i32.store\n");

            // Loop: decode each element
            out.push_str("    i32.const 0\n");
            out.push_str("    local.set $dec_list_i\n");

            out.push_str("    block $dec_list_break\n");
            out.push_str("      loop $dec_list_loop\n");
            out.push_str("        local.get $dec_list_i\n");
            out.push_str("        local.get $dec_list_len\n");
            out.push_str("        i32.ge_u\n");
            out.push_str("        br_if $dec_list_break\n");

            // Read child_index for element i
            out.push_str("        local.get $in_ptr\n");
            out.push_str("        local.get $dec_list_node_offset\n");
            out.push_str("        i32.add\n");
            out.push_str(&format!("        i32.const {}\n", child_indices_offset));
            out.push_str("        i32.add\n");
            out.push_str("        local.get $dec_list_i\n");
            out.push_str("        i32.const 4\n");
            out.push_str("        i32.mul\n");
            out.push_str("        i32.add\n");
            out.push_str("        i32.load\n");
            out.push_str("        local.set $dec_child_idx\n");

            // Find child node
            generate_dec_find_node_by_index(out);

            // Decode child
            let save = codec_reaches(elem_ty, &is_list_node);
            if save {
                emit_codec_push(out, &DEC_LIST_LOCALS);
            }
            generate_cgrf_decode_recursive(out, elem_ty);
            if save {
                emit_codec_pop(out, &DEC_LIST_LOCALS);
            }

            // Store decoded value in data array
            out.push_str("        local.get $dec_list_data\n");
            out.push_str("        local.get $dec_list_i\n");
            if elem_size > 1 {
                out.push_str(&format!("        i32.const {}\n", elem_size));
                out.push_str("        i32.mul\n");
            }
            out.push_str("        i32.add\n");
            out.push_str("        local.get $dec_result\n");
            out.push_str("        i32.store\n");

            // Increment
            out.push_str("        local.get $dec_list_i\n");
            out.push_str("        i32.const 1\n");
            out.push_str("        i32.add\n");
            out.push_str("        local.set $dec_list_i\n");
            out.push_str("        br $dec_list_loop\n");
            out.push_str("      end\n");
            out.push_str("    end\n");

            // Result = list pointer
            out.push_str("    local.get $dec_list_ptr\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::Tuple(elem_types) => {
            let child_indices_offset = 12; // 8 (node header) + 4 (child_count)

            out.push_str("    ;; decode tuple\n");

            // Save tuple node offset (survives child decoding)
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    local.set $dec_tuple_node_offset\n");

            // Allocate tuple: sum of type_size for each field
            let tuple_size: usize = elem_types.iter().map(type_size).sum();
            emit_alloc_const(out, "    ", tuple_size);
            out.push_str("    local.set $dec_tuple_ptr\n");

            // Decode each field
            let mut field_offset = 0;
            for (i, elem_ty) in elem_types.iter().enumerate() {
                out.push_str(&format!("    ;; decode tuple field {}\n", i));

                // Read child_index for field i from tuple node
                out.push_str("    local.get $in_ptr\n");
                out.push_str("    local.get $dec_tuple_node_offset\n");
                out.push_str("    i32.add\n");
                out.push_str(&format!("    i32.const {}\n", child_indices_offset + i * 4));
                out.push_str("    i32.add\n");
                out.push_str("    i32.load\n");
                out.push_str("    local.set $dec_child_idx\n");

                // Find child node
                generate_dec_find_node_by_index(out);

                // Decode child into tuple_ptr + field_offset
                emit_dec_field(out, elem_ty, field_offset);

                field_offset += type_size(elem_ty);
            }

            // Result = tuple pointer
            out.push_str("    local.get $dec_tuple_ptr\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::Result(ok_ty, err_ty) => {
            // Allocate result struct: [tag:i32, payload:max(T,E)]
            let ok_size = type_size(ok_ty);
            let err_size = type_size(err_ty);
            let payload_size = std::cmp::max(ok_size, err_size);
            let result_size = 4 + payload_size;

            out.push_str("    ;; decode result\n");
            emit_alloc_const(out, "    ", result_size);
            out.push_str("    local.set $dec_result\n");

            // Save result pointer (will be overwritten by child decode)
            out.push_str("    local.get $dec_result\n");
            out.push_str("    local.set $dec_opt_ptr\n"); // reuse for result ptr save

            // Where the node ends in [tag:u32, has_payload:u8, child_index:u32]. Counted from
            // the end: the ok and err types before it are as the sender wrote them, and a host
            // may write anything for the branch it doesn't use (Theater writes unit).
            // The tag is at node + 8 (header) + payload length - 9.
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.load\n"); // payload length
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 1\n");
            out.push_str("    i32.sub\n");
            out.push_str("    local.set $dec_opt_node_offset\n"); // reuse for the tag's offset

            // Read tag (0=ok, 1=err)
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_opt_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.load\n");
            out.push_str("    local.set $dec_tmp\n"); // tag

            // Store tag in result struct
            out.push_str("    local.get $dec_opt_ptr\n");
            out.push_str("    local.get $dec_tmp\n");
            out.push_str("    i32.store\n");

            // Read has_payload
            out.push_str("    local.get $in_ptr\n");
            out.push_str("    local.get $dec_opt_node_offset\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.const 4\n");
            out.push_str("    i32.add\n");
            out.push_str("    i32.load8_u\n");

            out.push_str("    (if\n");
            out.push_str("      (then\n");

            // Read child_index
            out.push_str("        local.get $in_ptr\n");
            out.push_str("        local.get $dec_opt_node_offset\n");
            out.push_str("        i32.add\n");
            out.push_str("        i32.const 5\n");
            out.push_str("        i32.add\n");
            out.push_str("        i32.load\n");
            out.push_str("        local.set $dec_child_idx\n");

            // Find child node
            generate_dec_find_node_by_index(out);

            // Decode based on tag: if tag == 0, it's ok (decode ok_ty), else err (decode err_ty)
            let save = codec_reaches(ok_ty, &is_opt_node) || codec_reaches(err_ty, &is_opt_node);
            if save {
                emit_codec_push(out, &DEC_OPT_LOCALS);
            }
            // with a 64-bit side, the store below goes by the tag again: keep it across a
            // nested decode (a load from the struct would be checked as an input read, #184)
            let wide = wide_scalar(ok_ty) || wide_scalar(err_ty);
            if wide {
                emit_codec_push(out, &["dec_tmp"]);
            }
            out.push_str("        local.get $dec_tmp\n"); // tag
            out.push_str("        (if\n");
            out.push_str("          (then\n");
            out.push_str("            ;; err payload\n");
            generate_cgrf_decode_recursive(out, err_ty);
            out.push_str("          )\n");
            out.push_str("          (else\n");
            out.push_str("            ;; ok payload\n");
            generate_cgrf_decode_recursive(out, ok_ty);
            out.push_str("          )\n");
            out.push_str("        )\n");
            if wide {
                emit_codec_pop(out, &["dec_tmp"]);
            }
            if save {
                emit_codec_pop(out, &DEC_OPT_LOCALS);
            }

            // Store payload at result_ptr + 4. With a 64-bit side, by the tag (kept above):
            // that side at its own width, the other as i32.
            if wide {
                out.push_str("        local.get $dec_tmp\n        (if\n          (then\n");
                emit_store_payload(out, err_ty, "$dec_opt_ptr", 4);
                out.push_str("          )\n          (else\n");
                emit_store_payload(out, ok_ty, "$dec_opt_ptr", 4);
                out.push_str("          )\n        )\n");
            } else {
                emit_store_payload(out, ok_ty, "$dec_opt_ptr", 4);
            }

            out.push_str("      )\n");
            out.push_str("    )\n");

            // Result = result struct pointer
            out.push_str("    local.get $dec_opt_ptr\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::Record(rec_name) => {
            // Record in memory: its fields contiguous, as a tuple's (the encoder's
            // layout). CGRF payload: [name_len][name][count][count x (field_len, field)]
            // [count child indices]; the names' lengths are read to find the indices.
            let fields: Vec<Type> = ENC_RECORDS.with(|t| {
                t.borrow()
                    .get(rec_name)
                    .map(|d| d.fields.iter().map(|f| f.ty.clone()).collect())
                    .unwrap_or_default()
            });
            out.push_str(&format!("    ;; decode record {rec_name}\n"));
            // $dec_tuple_node_offset walks the payload: past the name, then the count
            out.push_str("    local.get $dec_node_offset\n");
            out.push_str("    i32.const 8\n");
            out.push_str("    i32.add\n");
            out.push_str("    local.set $dec_tuple_node_offset\n");
            for skip in ["name", "count"] {
                out.push_str(&format!("    ;; past the record's {skip}\n"));
                out.push_str("    local.get $dec_tuple_node_offset\n");
                if skip == "name" {
                    out.push_str("    local.get $in_ptr\n");
                    out.push_str("    local.get $dec_tuple_node_offset\n");
                    out.push_str("    i32.add\n");
                    out.push_str("    i32.load\n");
                    out.push_str("    i32.add\n");
                } else {
                    out.push_str("    local.get $in_ptr\n");
                    out.push_str("    local.get $dec_tuple_node_offset\n");
                    out.push_str("    i32.add\n");
                    out.push_str("    i32.load\n");
                    out.push_str("    local.set $dec_child_idx\n");
                }
                out.push_str("    i32.const 4\n");
                out.push_str("    i32.add\n");
                out.push_str("    local.set $dec_tuple_node_offset\n");
            }
            // past each field name ($dec_child_idx counts them down)
            out.push_str("    (block $rec_names_done\n");
            out.push_str("      (loop $rec_names\n");
            out.push_str("        local.get $dec_child_idx\n");
            out.push_str("        i32.eqz\n");
            out.push_str("        br_if $rec_names_done\n");
            out.push_str("        local.get $dec_tuple_node_offset\n");
            out.push_str("        local.get $in_ptr\n");
            out.push_str("        local.get $dec_tuple_node_offset\n");
            out.push_str("        i32.add\n");
            out.push_str("        i32.load\n");
            out.push_str("        i32.add\n");
            out.push_str("        i32.const 4\n");
            out.push_str("        i32.add\n");
            out.push_str("        local.set $dec_tuple_node_offset\n");
            out.push_str("        local.get $dec_child_idx\n");
            out.push_str("        i32.const 1\n");
            out.push_str("        i32.sub\n");
            out.push_str("        local.set $dec_child_idx\n");
            out.push_str("        br $rec_names\n");
            out.push_str("      )\n");
            out.push_str("    )\n");
            // now at the child indices: decode each field into place, as a tuple's
            let size: usize = fields.iter().map(type_size).sum();
            emit_alloc_const(out, "    ", size);
            out.push_str("    local.set $dec_tuple_ptr\n");
            let mut field_offset = 0;
            for (i, fty) in fields.iter().enumerate() {
                out.push_str(&format!("    ;; decode record field {i}\n"));
                out.push_str("    local.get $in_ptr\n");
                out.push_str("    local.get $dec_tuple_node_offset\n");
                out.push_str("    i32.add\n");
                out.push_str(&format!("    i32.const {}\n", i * 4));
                out.push_str("    i32.add\n");
                out.push_str("    i32.load\n");
                out.push_str("    local.set $dec_child_idx\n");
                generate_dec_find_node_by_index(out);
                emit_dec_field(out, fty, field_offset);
                field_offset += type_size(fty);
            }
            out.push_str("    local.get $dec_tuple_ptr\n");
            out.push_str("    local.set $dec_result\n");
        }
        Type::Variant(name) => super::cgrf_variant::emit_decode_call(out, name),
        Type::Any | Type::Resource(_) | Type::Borrow(_) => {
            unreachable!("codec_levels refuses {ty:?}")
        }
    }
}

/// Store a decoded value of type `ty` at `dest + offset`. A 64-bit scalar is loaded again
/// from its node's payload (`$dec_node_offset`, which nothing has moved since its decode
/// found it) and stored at its own width: `$dec_result` is an i32, which truncated it
/// (3ceba0ec). Anything else is `$dec_result`, stored as i32 (f32's bits included).
pub(crate) fn emit_store_payload(out: &mut String, ty: &Type, dest: &str, offset: usize) {
    out.push_str(&format!("    local.get {dest}\n"));
    if offset > 0 {
        out.push_str(&format!("    i32.const {offset}\n    i32.add\n"));
    }
    let wide = match ty {
        Type::S64 | Type::U64 => Some(("i64.load", "i64.store")),
        Type::F64 => Some(("f64.load", "f64.store")),
        _ => None,
    };
    match wide {
        Some((load, store)) => out.push_str(&format!(
            "    local.get $in_ptr\n    local.get $dec_node_offset\n    i32.add\n    {load} offset=8\n    {store}\n"
        )),
        None => out.push_str("    local.get $dec_result\n    i32.store\n"),
    }
}

/// Whether a value of `ty` is a 64-bit scalar stored in place (see emit_store_payload).
pub(crate) fn wide_scalar(ty: &Type) -> bool {
    matches!(ty, Type::S64 | Type::U64 | Type::F64)
}

/// Decode the node at `$dec_node_offset` (a tuple's or record's field of type `ty`) into
/// `$dec_tuple_ptr + offset`, keeping the tuple locals across a nested tuple or record.
fn emit_dec_field(out: &mut String, ty: &Type, offset: usize) {
    if !wide_scalar(ty) {
        let save = codec_reaches(ty, &uses_dec_tuple_locals);
        if save {
            emit_codec_push(out, &DEC_TUPLE_LOCALS);
        }
        generate_cgrf_decode_recursive(out, ty);
        if save {
            emit_codec_pop(out, &DEC_TUPLE_LOCALS);
        }
    }
    emit_store_payload(out, ty, "$dec_tuple_ptr", offset);
}

/// Whether decoding `t` itself uses the tuple decoder's locals (a tuple or a record).
fn uses_dec_tuple_locals(t: &Type) -> bool {
    matches!(t, Type::Tuple(_) | Type::Record(_))
}

/// Compile an expression for REPL evaluation, producing a Pack package.
///
/// This generates a WASM module (not a full package) with Pack/Graph ABI calling convention.
/// The module exports an `eval` function with signature (i32, i32, i32, i32) -> i32.
pub fn compile_repl_expr_pack(
    expr_source: &str,
    bindings: &HashMap<String, InlineValue>,
    functions: &[Function],
) -> Result<Vec<u8>> {
    let ctx = CompileContext::new(expr_source.to_string(), "<repl>".to_string());

    // Parse the expression
    let tokens = tokenize(expr_source);
    if tokens.is_empty() {
        bail!("empty expression");
    }

    let (sexpr, _) = parse_sexpr(&tokens, 0).map_err(|e| ctx.located(e))?;

    // Inline variable bindings by transforming the SExpr
    let inlined_sexpr = inline_bindings(&sexpr, bindings);

    // Build function signatures from provided functions
    let mut signatures: HashMap<String, Signature> = HashMap::new();
    for func in functions {
        signatures.insert(
            func.name.clone(),
            Signature {
                params: func.params.iter().map(|p| p.ty.clone()).collect(),
                result: func.return_type.clone(),
            },
        );
    }

    // Parse the expression into an Expr AST
    let expr = parse_expr(
        &inlined_sexpr,
        &[],
        &signatures,
        &HashMap::new(),
        &HashMap::new(),
        &ctx,
    )?;

    // Infer the return type
    let return_type = check_expr(
        &expr,
        &HashMap::new(),
        &signatures,
        &HashMap::new(),
        &HashMap::new(),
        &HashMap::new(),
    )
    .map_err(|e| ctx.located_if_known(e))?;

    // Create the eval function
    let eval_fn = Function {
        name: "eval".to_string(),
        params: vec![],
        return_type,
        contract: Contract::default(),
        body: expr,
    };

    // Build the program
    let mut all_functions = functions.to_vec();
    all_functions.push(eval_fn);

    let mut prog = Program {
        functions: all_functions,
        imports: vec![],
        exports: vec![ExportDef::simple("eval".to_string())],
        globals: vec![],
        records: vec![],
        variants: vec![],
        resources: vec![],
        capabilities: HashSet::new(),
        world_config: None,
        data_segments: vec![],
    };

    // Type check
    let mut full_signatures = collect_signatures(&prog)?;
    type_check(&prog, &full_signatures, &ctx)?;
    prog.strip_locations();
    add_contract_checks(&mut prog, &mut full_signatures, Contracts::default())?;

    // Generate Pack/Graph ABI WAT
    let wat = generate_wat_pack(&prog, &full_signatures, &EmitOptions::default());

    // Convert WAT to WASM bytes (raw module, not component)
    let wasm_bytes = parse_str(&wat).context("failed to convert generated WAT to wasm")?;

    Ok(wasm_bytes)
}

/// Like compile_repl_expr_pack but returns WAT string instead of WASM bytes.
/// Useful for debugging and testing.
pub fn compile_repl_expr_pack_wat(
    expr_source: &str,
    bindings: &HashMap<String, InlineValue>,
    functions: &[Function],
) -> Result<String> {
    let ctx = CompileContext::new(expr_source.to_string(), "<repl>".to_string());

    let tokens = tokenize(expr_source);
    if tokens.is_empty() {
        bail!("empty expression");
    }

    let (sexpr, _) = parse_sexpr(&tokens, 0).map_err(|e| ctx.located(e))?;
    let inlined_sexpr = inline_bindings(&sexpr, bindings);

    let mut signatures: HashMap<String, Signature> = HashMap::new();
    for func in functions {
        signatures.insert(
            func.name.clone(),
            Signature {
                params: func.params.iter().map(|p| p.ty.clone()).collect(),
                result: func.return_type.clone(),
            },
        );
    }

    let expr = parse_expr(
        &inlined_sexpr,
        &[],
        &signatures,
        &HashMap::new(),
        &HashMap::new(),
        &ctx,
    )?;

    let return_type = check_expr(
        &expr,
        &HashMap::new(),
        &signatures,
        &HashMap::new(),
        &HashMap::new(),
        &HashMap::new(),
    )
    .map_err(|e| ctx.located_if_known(e))?;

    let eval_fn = Function {
        name: "eval".to_string(),
        params: vec![],
        return_type,
        contract: Contract::default(),
        body: expr,
    };

    let mut all_functions = functions.to_vec();
    all_functions.push(eval_fn);

    let mut prog = Program {
        functions: all_functions,
        imports: vec![],
        exports: vec![ExportDef::simple("eval".to_string())],
        globals: vec![],
        records: vec![],
        variants: vec![],
        resources: vec![],
        capabilities: HashSet::new(),
        world_config: None,
        data_segments: vec![],
    };

    let mut full_signatures = collect_signatures(&prog)?;
    type_check(&prog, &full_signatures, &ctx)?;
    prog.strip_locations();
    add_contract_checks(&mut prog, &mut full_signatures, Contracts::default())?;

    Ok(generate_wat_pack(
        &prog,
        &full_signatures,
        &EmitOptions::default(),
    ))
}
