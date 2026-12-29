use granite::compiler;
use std::sync::atomic::{AtomicUsize, Ordering};
use wasmtime::{Caller, Config, Engine, Instance, Linker, Module, Store};

static TEST_COUNTER: AtomicUsize = AtomicUsize::new(0);

/// Run `f` on a thread with a large stack. These codegen tests compile a sizable
/// Wisp preamble (`compile-expr` and friends), and the compiler recurses per
/// expression node, so compilation needs more than the default 2 MiB test stack.
fn run_big_stack<T: Send>(f: impl FnOnce() -> T + Send) -> T {
    std::thread::scope(|s| {
        match std::thread::Builder::new()
            .stack_size(1 << 30) // 1 GiB
            .spawn_scoped(s, f)
            .expect("failed to spawn big-stack thread")
            .join()
        {
            Ok(v) => v,
            Err(e) => std::panic::resume_unwind(e),
        }
    })
}

fn compile_and_run(source: &str) -> i32 {
    let test_id = TEST_COUNTER.fetch_add(1, Ordering::SeqCst);
    let temp_dir = std::env::temp_dir();
    let source_path = temp_dir.join(format!("test_codegen_{}.wisp", test_id));
    let out_base = temp_dir.join(format!("test_codegen_{}", test_id));

    std::fs::write(&source_path, source).expect("failed to write temp source");
    run_big_stack(|| {
        compiler::compile(&source_path, &out_base, compiler::EmitOptions::default())
            .expect("failed to compile")
    });

    let wasm_path = out_base.with_extension("wasm");
    let wasm_bytes = std::fs::read(&wasm_path).expect("failed to read wasm");

    let mut config = Config::new();
    config.wasm_tail_call(true); // Enable tail call optimization
    let engine = Engine::new(&config).expect("failed to create engine");
    let module = Module::new(&engine, &wasm_bytes).expect("failed to create module");
    let mut store = Store::new(&engine, ());
    let instance = Instance::new(&mut store, &module, &[]).expect("failed to instantiate");

    let func = instance
        .get_func(&mut store, "test-func")
        .expect("function 'test-func' not found");

    let memory = instance
        .get_memory(&mut store, "memory")
        .expect("memory not found");

    // Pack CGRF ABI: (in_ptr, in_len, out_ptr_ptr, out_len_ptr). The callee
    // allocates the output buffer and writes its address into the out_ptr_ptr slot
    // and the byte length into the out_len_ptr slot.
    let in_ptr: i32 = 0x1000;
    let in_len: i32 = 0;
    let out_ptr_ptr: i32 = 0x2000;
    let out_len_ptr: i32 = 0x2004;

    let mut results = [wasmtime::Val::I32(0)];
    func.call(
        &mut store,
        &[
            wasmtime::Val::I32(in_ptr),
            wasmtime::Val::I32(in_len),
            wasmtime::Val::I32(out_ptr_ptr),
            wasmtime::Val::I32(out_len_ptr),
        ],
        &mut results,
    )
    .expect("call failed");

    // Read the allocated output pointer, then the s32 payload of the CGRF result
    // node (16-byte CGRF header + 8-byte node header, so the value sits at +24).
    let mut ptr_buf = [0u8; 4];
    memory
        .read(&store, out_ptr_ptr as usize, &mut ptr_buf)
        .expect("failed to read output pointer");
    let out_ptr = i32::from_le_bytes(ptr_buf);

    let mut buf = [0u8; 4];
    memory
        .read(&store, (out_ptr + 24) as usize, &mut buf)
        .expect("failed to read result");
    i32::from_le_bytes(buf)
}

// Codegen preamble - includes sexpr type and codegen functions
const CODEGEN_PREAMBLE: &str = r#"
(variant sexpr
  (sym string)
  (num s32)
  (str string)
  (lst (list sexpr)))

(fn digit-to-string ((d s32)) string
  (if (i32.eq d (i32.const 0)) "0"
    (if (i32.eq d (i32.const 1)) "1"
      (if (i32.eq d (i32.const 2)) "2"
        (if (i32.eq d (i32.const 3)) "3"
          (if (i32.eq d (i32.const 4)) "4"
            (if (i32.eq d (i32.const 5)) "5"
              (if (i32.eq d (i32.const 6)) "6"
                (if (i32.eq d (i32.const 7)) "7"
                  (if (i32.eq d (i32.const 8)) "8"
                    "9"))))))))))

(fn i32-to-string-pos ((n s32) (acc string)) string
  (if (i32.eq n (i32.const 0))
    acc
    (let (digit (i32.rem_s n (i32.const 10)))
      (let (rest (i32.div_s n (i32.const 10)))
        (i32-to-string-pos rest (string-append (digit-to-string digit) acc))))))

(fn i32-to-string ((n s32)) string
  (if (i32.eq n (i32.const 0))
    "0"
    (if (i32.lt_s n (i32.const 0))
      (string-append "-" (i32-to-string-pos (i32.sub (i32.const 0) n) ""))
      (i32-to-string-pos n ""))))

(fn is-sym ((e sexpr)) s32
  (match e
    ((sym s) (i32.const 1))
    ((num n) (i32.const 0))
    ((str s) (i32.const 0))
    ((lst l) (i32.const 0))))

(fn is-num ((e sexpr)) s32
  (match e
    ((sym s) (i32.const 0))
    ((num n) (i32.const 1))
    ((str s) (i32.const 0))
    ((lst l) (i32.const 0))))

(fn is-lst ((e sexpr)) s32
  (match e
    ((sym s) (i32.const 0))
    ((num n) (i32.const 0))
    ((str s) (i32.const 0))
    ((lst l) (i32.const 1))))

(fn get-sym ((e sexpr)) string
  (match e
    ((sym s) s)
    ((num n) "")
    ((str s) "")
    ((lst l) "")))

(fn get-num ((e sexpr)) s32
  (match e
    ((sym s) (i32.const 0))
    ((num n) n)
    ((str s) (i32.const 0))
    ((lst l) (i32.const 0))))

(fn get-lst ((e sexpr)) (list sexpr)
  (match e
    ((sym s) (list-new sexpr))
    ((num n) (list-new sexpr))
    ((str s) (list-new sexpr))
    ((lst l) l)))

(fn is-wasm-instr ((s string)) s32
  (if (i32.lt_s (string-len s) (i32.const 4))
    (i32.const 0)
    (let (prefix (substring s (i32.const 0) (i32.const 4)))
      (if (string=? prefix "i32.")
        (i32.const 1)
        (if (string=? prefix "i64.")
          (i32.const 1)
          (if (string=? prefix "f32.")
            (i32.const 1)
            (if (string=? prefix "f64.")
              (i32.const 1)
              (i32.const 0))))))))

(fn compile-number ((n s32)) string
  (string-append "(i32.const " (string-append (i32-to-string n) ")")))

(fn compile-var ((name string)) string
  (string-append "(local.get $" (string-append name ")")))

(fn compile-args ((args (list sexpr)) (idx s32) (len s32) (acc string)) string
  (if (i32.ge_s idx len)
    acc
    (let (arg (list-get args idx))
      (let (compiled (compile-expr arg))
        (let (new-acc (if (i32.eq idx (i32.const 0))
                        compiled
                        (string-append acc (string-append " " compiled))))
          (compile-args args (i32.add idx (i32.const 1)) len new-acc))))))

(fn compile-wasm-call ((instr string) (args (list sexpr))) string
  (let (compiled-args (compile-args args (i32.const 0) (list-len args) ""))
    (string-append "(" (string-append instr (string-append " " (string-append compiled-args ")"))))))

(fn compile-fn-call ((name string) (args (list sexpr))) string
  (let (compiled-args (compile-args args (i32.const 0) (list-len args) ""))
    (string-append "(call $" (string-append name (string-append " " (string-append compiled-args ")"))))))

(fn build-args-list ((items (list sexpr)) (start s32) (len s32) (acc (list sexpr))) (list sexpr)
  (if (i32.le_s len (i32.const 0))
    acc
    (let (item (list-get items start))
      (build-args-list items (i32.add start (i32.const 1)) (i32.sub len (i32.const 1)) (list-push acc item)))))

(fn compile-expr ((expr sexpr)) string
  (match expr
    ((num n) (compile-number n))
    ((sym s) (compile-var s))
    ((str s) "(error: strings not supported)")
    ((lst items) (compile-list items))))

(fn compile-list ((items (list sexpr))) string
  (if (i32.eq (list-len items) (i32.const 0))
    "()"
    (let (head (list-get items (i32.const 0)))
      (if (is-sym head)
        (let (name (get-sym head))
          (if (string=? name "if")
            (if (i32.lt_s (list-len items) (i32.const 4))
              "(error: if needs 3 arguments)"
              (let (cond-expr (list-get items (i32.const 1)))
                (let (then-expr (list-get items (i32.const 2)))
                  (let (else-expr (list-get items (i32.const 3)))
                    (let (cond-wat (compile-expr cond-expr))
                      (let (then-wat (compile-expr then-expr))
                        (let (else-wat (compile-expr else-expr))
                          (string-append "(if (result i32) "
                            (string-append cond-wat
                              (string-append " (then "
                                (string-append then-wat
                                  (string-append ") (else "
                                    (string-append else-wat "))")))))))))))))
            (if (string=? name "let")
              (if (i32.lt_s (list-len items) (i32.const 3))
                "(error: let needs binding and body)"
                (let (binding (list-get items (i32.const 1)))
                  (let (body (list-get items (i32.const 2)))
                    (if (is-lst binding)
                      (let (binding-items (get-lst binding))
                        (if (i32.lt_s (list-len binding-items) (i32.const 2))
                          "(error: let binding needs name and value)"
                          (let (name-expr (list-get binding-items (i32.const 0)))
                            (let (value-expr (list-get binding-items (i32.const 1)))
                              (if (is-sym name-expr)
                                (let (var-name (get-sym name-expr))
                                  (let (value-wat (compile-expr value-expr))
                                    (let (body-wat (compile-expr body))
                                      (string-append "(local.tee $"
                                        (string-append var-name
                                          (string-append " "
                                            (string-append value-wat
                                              (string-append ") "
                                                body-wat))))))))
                                "(error: let binding name must be symbol)")))))
                      "(error: let binding must be a list)"))))
              (let (rest-start (i32.const 1))
                (let (rest-len (i32.sub (list-len items) (i32.const 1)))
                  (let (args (build-args-list items rest-start rest-len (list-new sexpr)))
                    (if (is-wasm-instr name)
                      (compile-wasm-call name args)
                      (compile-fn-call name args))))))))
        "(error: list head not symbol)"))))

(fn type-to-wat ((t string)) string
  (if (string=? t "s32")
    "i32"
    (if (string=? t "s64")
      "i64"
      (if (string=? t "f32")
        "f32"
        (if (string=? t "f64")
          "f64"
          "i32")))))

(fn compile-param ((param sexpr)) string
  (if (is-lst param)
    (let (items (get-lst param))
      (if (i32.ge_s (list-len items) (i32.const 2))
        (let (name-expr (list-get items (i32.const 0)))
          (let (type-expr (list-get items (i32.const 1)))
            (if (is-sym name-expr)
              (if (is-sym type-expr)
                (let (name (get-sym name-expr))
                  (let (type-name (get-sym type-expr))
                    (string-append "(param $"
                      (string-append name
                        (string-append " "
                          (string-append (type-to-wat type-name) ")"))))))
                "(error: param type not symbol)")
              "(error: param name not symbol)")))
        "(error: param needs name and type)"))
    "(error: param must be list)"))

(fn compile-params ((params (list sexpr)) (idx s32) (len s32) (acc string)) string
  (if (i32.ge_s idx len)
    acc
    (let (param (list-get params idx))
      (let (compiled (compile-param param))
        (let (new-acc (if (i32.eq idx (i32.const 0))
                        compiled
                        (string-append acc (string-append " " compiled))))
          (compile-params params (i32.add idx (i32.const 1)) len new-acc))))))

(fn compile-fn ((items (list sexpr))) string
  (if (i32.lt_s (list-len items) (i32.const 5))
    "(error: fn needs name, params, return type, and body)"
    (let (name-expr (list-get items (i32.const 1)))
      (let (params-expr (list-get items (i32.const 2)))
        (let (ret-type-expr (list-get items (i32.const 3)))
          (let (body-expr (list-get items (i32.const 4)))
            (if (is-sym name-expr)
              (if (is-lst params-expr)
                (if (is-sym ret-type-expr)
                  (let (name (get-sym name-expr))
                    (let (params (get-lst params-expr))
                      (let (ret-type (get-sym ret-type-expr))
                        (let (params-wat (compile-params params (i32.const 0) (list-len params) ""))
                          (let (body-wat (compile-expr body-expr))
                            (let (result-wat (string-append "(result " (string-append (type-to-wat ret-type) ")")))
                              (string-append "(func $"
                                (string-append name
                                  (string-append " "
                                    (string-append params-wat
                                      (string-append " "
                                        (string-append result-wat
                                          (string-append " "
                                            (string-append body-wat ")"))))))))))))))
                  "(error: return type not symbol)")
                "(error: params must be list)")
              "(error: fn name not symbol)")))))))
"#;

// ============================================================
// i32-to-string tests
// ============================================================

#[test]
fn test_i32_to_string_zero() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (i32-to-string (i32.const 0)) "0")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_i32_to_string_positive() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (i32-to-string (i32.const 42)) "42")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_i32_to_string_large() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (i32-to-string (i32.const 12345)) "12345")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_i32_to_string_negative() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (i32-to-string (i32.const -123)) "-123")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

// ============================================================
// compile-number tests
// ============================================================

#[test]
fn test_compile_number_positive() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (compile-number (i32.const 42)) "(i32.const 42)")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_number_zero() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (compile-number (i32.const 0)) "(i32.const 0)")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_number_negative() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (compile-number (i32.const -5)) "(i32.const -5)")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

// ============================================================
// compile-var tests
// ============================================================

#[test]
fn test_compile_var() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (compile-var "x") "(local.get $x)")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_var_longer_name() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (compile-var "my-variable") "(local.get $my-variable)")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

// ============================================================
// is-wasm-instr tests
// ============================================================

#[test]
fn test_is_wasm_instr_i32() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (is-wasm-instr "i32.add")))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_is_wasm_instr_i64() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (is-wasm-instr "i64.mul")))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_is_wasm_instr_f32() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (is-wasm-instr "f32.div")))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_is_wasm_instr_f64() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (is-wasm-instr "f64.const")))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_is_wasm_instr_no() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (is-wasm-instr "foo")
    (i32.const 0)
    (i32.const 1))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_is_wasm_instr_short() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (is-wasm-instr "i32")
    (i32.const 0)
    (i32.const 1))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

// ============================================================
// compile-expr tests
// ============================================================

#[test]
fn test_compile_expr_number() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (let (expr (num (i32.const 42)))
    (if (string=? (compile-expr expr) "(i32.const 42)")
      (i32.const 1)
      (i32.const 0)))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_expr_var() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (let (expr (sym "x"))
    (if (string=? (compile-expr expr) "(local.get $x)")
      (i32.const 1)
      (i32.const 0)))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_expr_wasm_const() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  ; Build (i32.const 42) as sexpr
  (let (items (list-push (list-push (list-new sexpr) (sym "i32.const")) (num (i32.const 42))))
    (let (expr (lst items))
      (if (string=? (compile-expr expr) "(i32.const (i32.const 42))")
        (i32.const 1)
        (i32.const 0))))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_expr_wasm_add() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  ; Build (i32.add 1 2) as sexpr
  (let (items (list-push (list-push (list-push (list-new sexpr)
                  (sym "i32.add"))
                  (num (i32.const 1)))
                  (num (i32.const 2))))
    (let (expr (lst items))
      (if (string=? (compile-expr expr) "(i32.add (i32.const 1) (i32.const 2))")
        (i32.const 1)
        (i32.const 0))))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_expr_fn_call() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  ; Build (foo 1 2) as sexpr
  (let (items (list-push (list-push (list-push (list-new sexpr)
                  (sym "foo"))
                  (num (i32.const 1)))
                  (num (i32.const 2))))
    (let (expr (lst items))
      (if (string=? (compile-expr expr) "(call $foo (i32.const 1) (i32.const 2))")
        (i32.const 1)
        (i32.const 0))))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_expr_nested() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  ; Build (i32.add x (i32.const 1)) as sexpr
  (let (inner-items (list-push (list-push (list-new sexpr) (sym "i32.const")) (num (i32.const 1))))
    (let (inner (lst inner-items))
      (let (outer-items (list-push (list-push (list-push (list-new sexpr) (sym "i32.add")) (sym "x")) inner))
        (let (expr (lst outer-items))
          (if (string=? (compile-expr expr) "(i32.add (local.get $x) (i32.const (i32.const 1)))")
            (i32.const 1)
            (i32.const 0))))))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

// ============================================================
// if expression tests
// ============================================================

#[test]
fn test_compile_if() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  ; Build (if 1 2 3) as sexpr
  (let (items (list-push (list-push (list-push (list-push (list-new sexpr)
                  (sym "if"))
                  (num (i32.const 1)))
                  (num (i32.const 2)))
                  (num (i32.const 3))))
    (let (expr (lst items))
      (if (string=? (compile-expr expr) "(if (result i32) (i32.const 1) (then (i32.const 2)) (else (i32.const 3)))")
        (i32.const 1)
        (i32.const 0))))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_if_with_vars() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  ; Build (if x y z) as sexpr
  (let (items (list-push (list-push (list-push (list-push (list-new sexpr)
                  (sym "if"))
                  (sym "x"))
                  (sym "y"))
                  (sym "z")))
    (let (expr (lst items))
      (if (string=? (compile-expr expr) "(if (result i32) (local.get $x) (then (local.get $y)) (else (local.get $z)))")
        (i32.const 1)
        (i32.const 0))))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

// ============================================================
// let expression tests
// ============================================================

#[test]
fn test_compile_let() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  ; Build (let (x 42) x) as sexpr
  ; binding = (x 42)
  (let (binding (lst (list-push (list-push (list-new sexpr) (sym "x")) (num (i32.const 42)))))
    (let (body (sym "x"))
      (let (items (list-push (list-push (list-push (list-new sexpr) (sym "let")) binding) body))
        (let (expr (lst items))
          (if (string=? (compile-expr expr) "(local.tee $x (i32.const 42)) (local.get $x)")
            (i32.const 1)
            (i32.const 0))))))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

// ============================================================
// function compilation tests
// ============================================================

#[test]
fn test_type_to_wat() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (type-to-wat "s32") "i32")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_type_to_wat_s64() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  (if (string=? (type-to-wat "s64") "i64")
    (i32.const 1)
    (i32.const 0))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_param() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  ; Build (x s32) as sexpr
  (let (param (lst (list-push (list-push (list-new sexpr) (sym "x")) (sym "s32"))))
    (if (string=? (compile-param param) "(param $x i32)")
      (i32.const 1)
      (i32.const 0)))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compile_fn_simple() {
    let source = format!(
        r#"{}
(export (fn test-func () s32
  ; Build (fn add ((x s32)) s32 x) as sexpr
  ; params = ((x s32))
  (let (param (lst (list-push (list-push (list-new sexpr) (sym "x")) (sym "s32"))))
    (let (params (lst (list-push (list-new sexpr) param)))
      (let (items (list-push (list-push (list-push (list-push (list-push (list-new sexpr)
                      (sym "fn"))
                      (sym "identity"))
                      params)
                      (sym "s32"))
                      (sym "x")))
        (let (fn-expr (lst items))
          (if (string=? (compile-fn items) "(func $identity (param $x i32) (result i32) (local.get $x))")
            (i32.const 1)
            (i32.const 0))))))))
"#,
        CODEGEN_PREAMBLE
    );
    assert_eq!(compile_and_run(&source), 1);
}

#[test]
fn test_compound_type_ascription() {
    // `(expr : (list s32))` -- compound-type ascription now parses + checks
    // (was scalar-only). A same-type annotation is an identity (no-op) ascription.
    let source = r#"
(export (fn test-func () s32
  (let (xs (list-push (list-push (list-new s32) (i32.const 10)) (i32.const 20)))
    (list-len (xs : (list s32))))))
"#;
    assert_eq!(compile_and_run(source), 2);
}

#[test]
fn test_scalar_cast_via_colon_preserved() {
    // The colon form still performs a numeric widening cast when the types differ.
    let source = r#"
(export (fn test-func () s32 (i32.wrap_i64 ((i32.const 42) : s64))))
"#;
    assert_eq!(compile_and_run(source), 42);
}

#[test]
fn test_scalar_cast_u8_masks_runtime_value() {
    // A runtime cast to u8 masks to 8 bits: 300 & 0xFF == 44. (A literal `(u8 300)`
    // would merely retype; this uses an add so the value is computed at runtime.)
    let source = r#"
(export (fn test-func () s32
  (s32 (u8 (i32.add (i32.const 299) (i32.const 1))))))
"#;
    assert_eq!(compile_and_run(source), 44);
}

#[test]
fn test_scalar_cast_u8_in_range_roundtrips() {
    // Values already inside u8's range survive the mask unchanged.
    let source = r#"
(export (fn test-func () s32
  (s32 (u8 (i32.add (i32.const 100) (i32.const 1))))))
"#;
    assert_eq!(compile_and_run(source), 101);
}

#[test]
fn test_scalar_cast_u16_masks_runtime_value() {
    // 0x10001 & 0xFFFF == 1.
    let source = r#"
(export (fn test-func () s32
  (s32 (u16 (i32.add (i32.const 65536) (i32.const 1))))))
"#;
    assert_eq!(compile_and_run(source), 1);
}

#[test]
fn test_scalar_cast_bool_nonzero_is_one() {
    // Any nonzero value casts to bool as 1.
    let source = r#"
(export (fn test-func () s32
  (s32 (bool (i32.add (i32.const 5) (i32.const 2))))))
"#;
    assert_eq!(compile_and_run(source), 1);
}

#[test]
fn test_scalar_cast_bool_zero_is_zero() {
    let source = r#"
(export (fn test-func () s32
  (s32 (bool (i32.sub (i32.const 5) (i32.const 5))))))
"#;
    assert_eq!(compile_and_run(source), 0);
}

#[test]
fn test_scalar_cast_through_i64_and_back() {
    // i32-backed u8 -> i64-backed s64 (extend) -> back to s32 (wrap): 201 preserved.
    let source = r#"
(export (fn test-func () s32
  (s32 (s64 (u8 (i32.add (i32.const 200) (i32.const 1)))))))
"#;
    assert_eq!(compile_and_run(source), 201);
}

#[test]
fn test_scalar_cast_colon_form_u8_masks() {
    // The colon form reaches the same conversion matrix: 300 & 0xFF == 44.
    let source = r#"
(export (fn test-func () s32
  (s32 ((i32.add (i32.const 299) (i32.const 1)) : u8))))
"#;
    assert_eq!(compile_and_run(source), 44);
}

#[test]
fn test_generic_variant_single_param_inferred() {
    // A generic variant monomorphized by inference from the constructor argument:
    // (box s32) instantiated, wrap/unwrap round-trip returns 42.
    let source = r#"
(variant (box T) (wrap T))
(fn unwrap ((b (box s32))) s32 (match b ((wrap x) x)))
(export (fn test-func () s32 (unwrap (wrap (i32.const 42)))))
"#;
    assert_eq!(compile_and_run(source), 42);
}

#[test]
fn test_generic_variant_nullary_via_annotation() {
    // The nullary `none` case can't be inferred from arguments; the `: (opt s32)`
    // annotation supplies the instantiation. get-or returns the default, 7.
    let source = r#"
(variant (opt T) (some T) (none))
(fn get-or ((o (opt s32)) (d s32)) s32 (match o ((some x) x) ((none) d)))
(export (fn test-func () s32 (get-or ((none) : (opt s32)) (i32.const 7))))
"#;
    assert_eq!(compile_and_run(source), 7);
}

#[test]
fn test_generic_variant_some_case_inferred() {
    // The `some` case infers T from its argument; get-or returns the payload, 5.
    let source = r#"
(variant (opt T) (some T) (none))
(fn get-or ((o (opt s32)) (d s32)) s32 (match o ((some x) x) ((none) d)))
(export (fn test-func () s32 (get-or (some (i32.const 5)) (i32.const 0))))
"#;
    assert_eq!(compile_and_run(source), 5);
}

#[test]
fn test_generic_variant_two_type_params() {
    // Two type parameters, both inferred from the constructor arguments:
    // (pair s32 s64); the first projection returns 11.
    let source = r#"
(variant (pair A B) (mk A B))
(fn fst2 ((p (pair s32 s64))) s32 (match p ((mk a b) a)))
(export (fn test-func () s32 (fst2 (mk (i32.const 11) (i64.const 99)))))
"#;
    assert_eq!(compile_and_run(source), 11);
}

#[test]
fn test_generic_record_two_params_inferred() {
    // A generic record monomorphized from the field argument types; both fields
    // read back and summed: 30 + 12 == 42.
    let source = r#"
(record (pair A B) (fst A) (snd B))
(fn add-pair ((p (pair s32 s32))) s32 (i32.add (pair.fst p) (pair.snd p)))
(export (fn test-func () s32
  (let (p (pair (i32.const 30) (i32.const 12)))
    (add-pair p))))
"#;
    assert_eq!(compile_and_run(source), 42);
}

#[test]
fn test_generic_record_mixed_field_widths() {
    // Fields of different concrete types (s32 and s64); the s64 field is read
    // and truncated: 5 + 37 == 42.
    let source = r#"
(record (pair A B) (fst A) (snd B))
(fn use-pair ((p (pair s32 s64))) s32
  (i32.add (pair.fst p) (i32.wrap_i64 (pair.snd p))))
(export (fn test-func () s32
  (use-pair (pair (i32.const 5) (i64.const 37)))))
"#;
    assert_eq!(compile_and_run(source), 42);
}

#[test]
fn test_generic_record_two_instantiations_coexist() {
    // The same generic record at two different type pairs, each its own nominal
    // record: fst of (pair s32 s32) + fst of (pair s32 s64) == 7 + 3 == 10.
    let source = r#"
(record (pair A B) (fst A) (snd B))
(fn fst-ii ((p (pair s32 s32))) s32 (pair.fst p))
(fn fst-il ((p (pair s32 s64))) s32 (pair.fst p))
(export (fn test-func () s32
  (i32.add (fst-ii (pair (i32.const 7) (i32.const 1)))
           (fst-il (pair (i32.const 3) (i64.const 9))))))
"#;
    assert_eq!(compile_and_run(source), 10);
}

#[test]
fn test_generic_variant_two_instantiations_coexist() {
    // The same generic variant instantiated at two different types in one program;
    // each gets its own nominal variant. unwrap-s32 (box s32) + a truncated
    // (box s64): 42 + 8 == 50.
    let source = r#"
(variant (box T) (wrap T))
(fn unwrap-s32 ((b (box s32))) s32 (match b ((wrap x) x)))
(fn unwrap-s64 ((b (box s64))) s32 (match b ((wrap x) (i32.wrap_i64 x))))
(export (fn test-func () s32
  (i32.add (unwrap-s32 (wrap (i32.const 42)))
           (unwrap-s64 (wrap (i64.const 8))))))
"#;
    assert_eq!(compile_and_run(source), 50);
}

/// Compile a module exporting `test-func` over a unit host import `(note n)`, which
/// returns nothing as theater's log does, run it, and return what it noted.
fn run_noting(body: &str) -> Vec<i32> {
    let source = format!(
        r#"(import test:host/notes note ((n s32)) unit)
        (variant shape (dot) (square s32) (rect s32 s32))
        {body}"#
    );
    let test_id = TEST_COUNTER.fetch_add(1, Ordering::SeqCst);
    let temp_dir = std::env::temp_dir();
    let source_path = temp_dir.join(format!("test_codegen_{}.wisp", test_id));
    let out_base = temp_dir.join(format!("test_codegen_{}", test_id));
    std::fs::write(&source_path, &source).expect("failed to write temp source");
    run_big_stack(|| {
        compiler::compile(&source_path, &out_base, compiler::EmitOptions::default())
            .expect("failed to compile")
    });
    let wasm = std::fs::read(out_base.with_extension("wasm")).expect("failed to read wasm");

    let mut config = Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config).expect("failed to create engine");
    let module =
        Module::new(&engine, &wasm).unwrap_or_else(|e| panic!("invalid wasm: {e:?}\n{source}"));
    let mut store = Store::new(&engine, Vec::new());
    let mut linker = Linker::new(&engine);
    linker
        .func_wrap(
            "test:host/notes",
            "note",
            |mut caller: Caller<'_, Vec<i32>>, ptr: i32, len: i32, out: i32, out_len: i32| -> i32 {
                let memory = caller.get_export("memory").unwrap().into_memory().unwrap();
                let mut args = vec![0u8; len as usize];
                memory.read(&caller, ptr as usize, &mut args).unwrap();
                match pack::decode(&args).expect("note's arguments decode") {
                    pack::abi::Value::S32(n) => caller.data_mut().push(n),
                    other => panic!("note got {other:?}"),
                }
                memory.write(&mut caller, out as usize, &[0; 4]).unwrap();
                memory
                    .write(&mut caller, out_len as usize, &[0; 4])
                    .unwrap();
                0
            },
        )
        .unwrap();
    let instance = linker.instantiate(&mut store, &module).unwrap();
    let func = instance
        .get_typed_func::<(i32, i32, i32, i32), i32>(&mut store, "test-func")
        .unwrap();
    func.call(&mut store, (0x1000, 0, 0x2000, 0x2004))
        .expect("call failed");
    store.into_data()
}

/// What the unit expression `expr` notes, both with a value after it and in tail
/// position, where its arms are tail calls.
fn noted(expr: &str) -> Vec<i32> {
    let mid = run_noting(&format!(
        "(export (fn test-func () s32 (begin {expr} (i32.const 1))))"
    ));
    let tail = run_noting(&format!(
        "(fn tail () unit {expr}) (export (fn test-func () s32 (begin (tail) (i32.const 1))))"
    ));
    assert_eq!(mid, tail, "{expr}");
    mid
}

#[test]
fn if_with_unit_arms() {
    assert_eq!(noted("(if (i32.eq 0 0) (note 1) (note 2))"), [1]);
    assert_eq!(noted("(if (i32.eq 0 1) (note 1) (note 2))"), [2]);
    assert_eq!(
        noted("(if (i32.eq 0 1) (note 1) (if (i32.eq 0 0) (note 3) (note 4)))"),
        [3]
    );
    assert_eq!(
        noted("(let (u (if (i32.eq 0 0) (note 1) (note 2))) (note 5))"),
        [1, 5]
    );
}

#[test]
fn match_with_unit_arms() {
    // result, option and variant scrutinees each have their own code
    let result = "((ok i) (note i)) ((err e) (note 2))";
    assert_eq!(noted(&format!("(match (ok s32 string 7) {result})")), [7]);
    assert_eq!(
        noted(&format!("(match (err s32 string \"no\") {result})")),
        [2]
    );
    let option = "((some i) (note i)) ((none) (note 2))";
    assert_eq!(noted(&format!("(match (some s32 5) {option})")), [5]);
    assert_eq!(noted(&format!("(match (none s32) {option})")), [2]);
    let variant = "((dot) (note 1)) ((square a) (note a)) ((rect a b) (note b))";
    assert_eq!(noted(&format!("(match (dot) {variant})")), [1]);
    assert_eq!(noted(&format!("(match (rect 3 4) {variant})")), [4]);
    // a wildcard as the last arm
    assert_eq!(
        noted("(match (square 6) ((dot) (note 1)) ((_) (note 9)))"),
        [9]
    );
}

/// A unit leaves nothing on the wasm stack, and can still be stored and read back:
/// `(ok unit string (log "x"))` and `(let (u (log "x")) u)` were invalid wasm.
#[test]
fn unit_values_are_stored_and_read() {
    assert_eq!(noted("(let (u (note 1)) u)"), [1]);
    assert!(noted("(begin (tuple) (tuple))").is_empty());
    assert_eq!(
        noted("(match (ok unit string (note 1)) ((ok u) (begin u (note 2) u)) ((err e) (note 3)))"),
        [1, 2]
    );
    assert_eq!(
        noted("(match (err string unit (note 1)) ((ok s) (note 2)) ((err u) u))"),
        [1]
    );
    assert_eq!(
        noted("(match (some unit (note 1)) ((some u) u) ((none) (note 2)))"),
        [1]
    );
    assert_eq!(
        noted("(list-get (list-push (list-new unit) (note 4)) 0)"),
        [4]
    );
    assert_eq!(
        noted("(let (pair (tuple (note 1) 5 (note 2))) (note 3))"),
        [1, 2, 3]
    );
    // a record's field, a variant's payload, an argument and a parameter
    assert_eq!(
        run_noting(
            r#"(record box (before s32) (u unit) (after s32))
            (variant held (hold unit s32))
            (fn pass ((a s32) (u unit) (b s32)) unit (begin (note a) (note b) u))
            (export (fn test-func () s32
              (let (b (box 5 (note 1) 6))
                (begin
                  (pass 7 (box.u b) (box.after b))
                  (match (hold (note 2) 8) ((hold u n) (begin u (note n))))
                  (i32.const 1)))))"#
        ),
        [1, 7, 6, 2, 8]
    );
}
