use granite::compiler;

use std::path::{Path, PathBuf};

use anyhow::{Context, Result, anyhow, bail};
use clap::{Parser, Subcommand};
use wasmtime::{Engine, Instance, Module, Store};

use crate::compiler::CompileArtifacts;

mod run;

#[derive(Parser)]
#[command(
    name = "granite",
    version,
    about = "The Granite compiler: typed S-expressions to WebAssembly"
)]
struct Cli {
    #[command(subcommand)]
    command: Command,
}

#[derive(Subcommand)]
enum Command {
    /// Compile an S-expression source file to a `.wasm` package.
    Compile {
        /// Path to the input Lisp file.
        #[arg(value_name = "SOURCE")]
        source: PathBuf,
        /// Basename for the artifacts (defaults to `<dir>/compiled/<stem>`).
        #[arg(value_name = "OUT_STEM")]
        out: Option<String>,
        /// Also write the readable `.wat` disassembly.
        #[arg(long = "emit-wat")]
        emit_wat: bool,
        /// Also write the `.pact` text interface (already embedded in the wasm).
        #[arg(long = "emit-pact")]
        emit_pact: bool,
        /// Build the debug heap: poison freed blocks, trap on a double free or a
        /// write to a free block's header.
        #[arg(long = "debug-heap")]
        debug_heap: bool,
        /// Do not count references: objects are never freed and list-push
        /// writes in place (the pre-stage-4 heap).
        #[arg(long = "no-rc")]
        no_rc: bool,
        /// Which contracts to check at run time: off, requires, or all (requires and
        /// ensures).
        #[arg(long, value_name = "LEVEL", default_value = "requires")]
        contracts: compiler::Contracts,
    },
    /// Evaluate a source file directly with the tree-walking interpreter — no
    /// compile-to-wasm step. Runs the shared front/middle (so the full type system
    /// still applies), then interprets the entry function. Import calls go to a
    /// built-in stdio host: `(print s)` / `(write-line s)` write to stdout.
    Eval {
        /// Path to the input Lisp file.
        #[arg(value_name = "SOURCE")]
        source: PathBuf,
        /// Nullary function to evaluate (defaults to `main`).
        #[arg(long, value_name = "NAME", default_value = "main")]
        entry: String,
        /// Which contracts to check: off, requires, or all (requires and ensures).
        #[arg(long, value_name = "LEVEL", default_value = "requires")]
        contracts: compiler::Contracts,
    },
    /// Call a function exported from a compiled package, and print its result.
    Run {
        /// Path to the wasm package produced by `granite compile`.
        #[arg(value_name = "WASM")]
        package: PathBuf,
        /// Name of the exported function to invoke.
        #[arg(value_name = "FUNC")]
        func: String,
        /// Its arguments: numbers, true/false, and strings, read by the types the
        /// function declares. After `--`, a string may start with `-`.
        #[arg(value_name = "ARGS", allow_negative_numbers = true)]
        args: Vec<String>,
        /// Dependencies to satisfy imports, in the form `module=path.wasm`.
        #[arg(long = "dep", value_name = "MOD=PATH")]
        dep: Vec<String>,
    },
    /// Run a function from any core WebAssembly module, with raw i32 arguments (`run`
    /// is the one for compiled packages).
    RunModule {
        /// Path to the wasm module.
        #[arg(value_name = "WASM")]
        module: PathBuf,
        /// Name of the exported function to invoke.
        #[arg(value_name = "FUNC")]
        func: String,
        /// Integer arguments to pass to the function.
        #[arg(value_name = "ARGS")]
        args: Vec<i32>,
        /// String input to pass to the function (for CGRF encoding).
        #[arg(long = "input", value_name = "STRING")]
        input: Option<String>,
        /// Dependencies to satisfy imports, in the form `module=path.wasm`.
        #[arg(long = "dep", value_name = "MOD=PATH")]
        dep: Vec<String>,
    },
}

fn main() -> Result<()> {
    let cli = Cli::parse();
    // `eval` runs the front end and the tree-walking evaluator, which both recurse
    // per nesting level, on this thread, so give it a 1 GiB stack (reserved, not
    // committed). `compile` starts a thread of its own (compiler::compile_keeping).
    std::thread::Builder::new()
        .stack_size(1 << 30)
        .spawn(move || run(cli))?
        .join()
        .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
}

fn run(cli: Cli) -> Result<()> {
    match cli.command {
        Command::Compile {
            source,
            out,
            emit_wat,
            emit_pact,
            debug_heap,
            no_rc,
            contracts,
        } => run_compile(
            &source,
            out.as_deref(),
            compiler::EmitOptions {
                wat: emit_wat,
                pact: emit_pact,
                debug_heap,
                rc: !no_rc,
                contracts,
            },
        )?,
        Command::Eval {
            source,
            entry,
            contracts,
        } => run_eval(&source, &entry, contracts)?,
        Command::Run {
            package,
            func,
            args,
            dep,
        } => run::run_package(&package, &func, &args, &dep)?,
        Command::RunModule {
            module,
            func,
            args,
            input,
            dep,
        } => run_module(&module, &func, &args, input.as_deref(), &dep)?,
    }

    Ok(())
}

fn run_compile(source: &Path, out: Option<&str>, emit: compiler::EmitOptions) -> Result<()> {
    let out_base = derive_out_base(source, out)?;

    let artifacts = compiler::compile(source, &out_base, emit)?;
    print_artifacts(&artifacts);
    Ok(())
}

/// A minimal console host for `granite eval`: imported `print`/`write-line` calls
/// write their string argument to stdout. This is the real-binary counterpart of
/// the capturing test host — the same `Host` seam, backed by stdout instead of a
/// `Vec`. More capabilities (a store, a clock, …) slot in as further match arms.
struct StdHost;

impl compiler::Host for StdHost {
    fn call(
        &mut self,
        _module: &str,
        name: &str,
        args: &[compiler::Value],
    ) -> Result<compiler::Value> {
        match name {
            "print" | "write-line" => {
                let text = match args.first() {
                    Some(compiler::Value::Str(s)) => s.clone(),
                    Some(other) => other.to_string(),
                    None => String::new(),
                };
                if name == "print" {
                    print!("{text}");
                } else {
                    println!("{text}");
                }
                use std::io::Write;
                std::io::stdout().flush().ok();
                Ok(compiler::Value::Int(0))
            }
            other => bail!("eval host: no such import '{other}'"),
        }
    }
}

fn run_eval(source: &Path, entry: &str, contracts: compiler::Contracts) -> Result<()> {
    let src =
        std::fs::read_to_string(source).with_context(|| format!("reading {}", source.display()))?;
    let base_dir = source.parent().unwrap_or_else(|| Path::new("."));
    let mut host = StdHost;
    let options = compiler::EvalOptions {
        file: source.display().to_string(),
        contracts,
    };
    let value = compiler::eval_source_with_options(&src, base_dir, entry, &options, &mut host)?;
    println!("{value}");
    Ok(())
}

fn derive_out_base(source: &Path, out: Option<&str>) -> Result<PathBuf> {
    let parent = source
        .parent()
        .map(Path::to_path_buf)
        .unwrap_or_else(|| PathBuf::from("."));

    match out {
        // An explicit out-stem is used verbatim (relative to CWD) — the escape hatch.
        Some(raw) => Ok(PathBuf::from(raw)),
        // By default, artifacts go in a `compiled/` subfolder next to the source,
        // so source directories stay clean (Racket-style `compiled/`).
        None => {
            let stem = source
                .file_stem()
                .and_then(|s| s.to_str())
                .with_context(|| format!("{} has no valid file stem", source.display()))?;
            Ok(parent.join("compiled").join(stem))
        }
    }
}

fn print_artifacts(artifacts: &CompileArtifacts) {
    println!("Wrote:");
    println!("  {}", artifacts.wasm.display());
    if let Some(wat) = &artifacts.wat {
        println!("  {}", wat.display());
    }
    if let Some(pact) = &artifacts.pact {
        println!("  {}", pact.display());
    }
}

fn parse_dep_arg(dep: &str) -> Result<(String, PathBuf)> {
    let (module, path) = dep
        .split_once('=')
        .ok_or_else(|| anyhow!("--dep expects format module=path.wasm"))?;
    if module.is_empty() {
        bail!("--dep module name cannot be empty");
    }
    if path.is_empty() {
        bail!("--dep path cannot be empty");
    }
    Ok((module.to_string(), PathBuf::from(path)))
}

/// Load a core module and satisfy its imports from `deps` (`module=path.wasm`).
fn instantiate(module_path: &Path, deps: &[String]) -> Result<(Store<()>, Instance)> {
    let mut config = wasmtime::Config::new();
    config.wasm_tail_call(true);
    let engine = Engine::new(&config)?;
    let module = Module::from_file(&engine, module_path)
        .with_context(|| format!("failed to load module {}", module_path.display()))?;
    let mut store = Store::new(&engine, ());

    // Load and instantiate dependency modules
    let mut dep_instances: std::collections::HashMap<String, Instance> =
        std::collections::HashMap::new();
    for dep_str in deps {
        let (name, path) = parse_dep_arg(dep_str)?;
        let dep_module = Module::from_file(&engine, &path)
            .with_context(|| format!("failed to load dependency module {}", path.display()))?;
        let dep_instance = Instance::new(&mut store, &dep_module, &[]).with_context(|| {
            format!("failed to instantiate dependency module {}", path.display())
        })?;
        dep_instances.insert(name, dep_instance);
    }

    // Build CGRF bridge functions for each import.
    // Each bridge copies data between the caller's memory and the dep's memory,
    // since each module has its own isolated linear memory.
    let mut imports: Vec<wasmtime::Extern> = Vec::new();
    for import in module.imports() {
        let dep_name = import.module().to_string();
        let func_name = import.name().to_string();
        let dep_instance = *dep_instances.get(&dep_name).ok_or_else(|| {
            anyhow!(
                "it imports '{func_name}' from '{dep_name}': pass --dep {dep_name}=<path to its .wasm>"
            )
        })?;

        // Get the dep's exported function and memory handles
        let dep_func = dep_instance
            .get_func(&mut store, &func_name)
            .ok_or_else(|| anyhow!("dependency '{}' missing export '{}'", dep_name, func_name))?;
        let dep_memory = dep_instance
            .get_memory(&mut store, "memory")
            .ok_or_else(|| anyhow!("dependency '{}' has no memory export", dep_name))?;
        let dep_alloc = dep_instance
            .get_func(&mut store, "__pack_alloc")
            .ok_or_else(|| anyhow!("dependency '{}' missing __pack_alloc", dep_name))?;

        let bridge = wasmtime::Func::new(
            &mut store,
            wasmtime::FuncType::new(
                &engine,
                [
                    wasmtime::ValType::I32,
                    wasmtime::ValType::I32,
                    wasmtime::ValType::I32,
                    wasmtime::ValType::I32,
                ],
                [wasmtime::ValType::I32],
            ),
            move |mut caller: wasmtime::Caller<'_, ()>,
                  params: &[wasmtime::Val],
                  results: &mut [wasmtime::Val]| {
                let in_ptr = params[0].unwrap_i32() as usize;
                let in_len = params[1].unwrap_i32() as usize;
                let out_ptr_ptr = params[2].unwrap_i32() as usize;
                let out_len_ptr = params[3].unwrap_i32() as usize;

                // 1. Read CGRF input from caller's memory
                let caller_memory = caller
                    .get_export("memory")
                    .and_then(|e| e.into_memory())
                    .ok_or_else(|| wasmtime::Error::msg("caller has no memory export"))?;
                let mut in_buf = vec![0u8; in_len];
                if in_len > 0 {
                    caller_memory
                        .read(&caller, in_ptr, &mut in_buf)
                        .map_err(|e| {
                            wasmtime::Error::msg(format!("failed to read caller input: {}", e))
                        })?;
                }

                // 2. Decode, re-encode, and write to dep's memory
                let cgrf_bytes = if in_len > 0 {
                    // Decode from caller, re-encode for dep (same format, but
                    // we need to place bytes in dep's address space)
                    in_buf.clone()
                } else {
                    // No input — encode empty tuple
                    pack::encode(&pack::abi::Value::Tuple(vec![])).map_err(|e| {
                        wasmtime::Error::msg(format!("failed to encode empty input: {}", e))
                    })?
                };

                // Allocate input buffer in dep's memory
                let mut alloc_result = [wasmtime::Val::I32(0)];
                dep_alloc
                    .call(
                        &mut caller,
                        &[wasmtime::Val::I32(cgrf_bytes.len() as i32)],
                        &mut alloc_result,
                    )
                    .map_err(|e| wasmtime::Error::msg(format!("dep __pack_alloc failed: {}", e)))?;
                let dep_in_ptr = alloc_result[0].unwrap_i32();

                dep_memory
                    .write(&mut caller, dep_in_ptr as usize, &cgrf_bytes)
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("failed to write to dep memory: {}", e))
                    })?;

                // Allocate slots for output ptr and len in dep's memory
                dep_alloc
                    .call(&mut caller, &[wasmtime::Val::I32(8)], &mut alloc_result)
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("dep __pack_alloc for slots failed: {}", e))
                    })?;
                let dep_slots_ptr = alloc_result[0].unwrap_i32();
                dep_memory
                    .write(&mut caller, dep_slots_ptr as usize, &[0u8; 8])
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("failed to init dep slots: {}", e))
                    })?;

                // 3. Call the dep's function
                let mut call_result = [wasmtime::Val::I32(0)];
                dep_func
                    .call(
                        &mut caller,
                        &[
                            wasmtime::Val::I32(dep_in_ptr),
                            wasmtime::Val::I32(cgrf_bytes.len() as i32),
                            wasmtime::Val::I32(dep_slots_ptr),
                            wasmtime::Val::I32(dep_slots_ptr + 4),
                        ],
                        &mut call_result,
                    )
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("dep function call failed: {}", e))
                    })?;

                // A call that failed has an error text there, not a result: pass on the
                // status alone, as a host does whose function fails.
                let status = call_result[0].unwrap_i32();
                if status != 0 {
                    results[0] = wasmtime::Val::I32(status);
                    return Ok(());
                }

                // 4. Read output from dep's memory
                let mut ptr_buf = [0u8; 4];
                let mut len_buf = [0u8; 4];
                dep_memory
                    .read(&caller, dep_slots_ptr as usize, &mut ptr_buf)
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("failed to read dep out_ptr: {}", e))
                    })?;
                dep_memory
                    .read(&caller, (dep_slots_ptr + 4) as usize, &mut len_buf)
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("failed to read dep out_len: {}", e))
                    })?;
                let dep_out_ptr = i32::from_le_bytes(ptr_buf) as usize;
                let dep_out_len = i32::from_le_bytes(len_buf) as usize;

                let mut out_buf = vec![0u8; dep_out_len];
                dep_memory
                    .read(&caller, dep_out_ptr, &mut out_buf)
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("failed to read dep output: {}", e))
                    })?;

                // 5. Allocate output buffer in caller's memory and write result
                let caller_alloc = caller
                    .get_export("__pack_alloc")
                    .and_then(|e| e.into_func())
                    .ok_or_else(|| wasmtime::Error::msg("caller has no __pack_alloc"))?;

                caller_alloc
                    .call(
                        &mut caller,
                        &[wasmtime::Val::I32(out_buf.len() as i32)],
                        &mut alloc_result,
                    )
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("caller __pack_alloc failed: {}", e))
                    })?;
                let caller_out_ptr = alloc_result[0].unwrap_i32() as usize;

                let caller_memory = caller
                    .get_export("memory")
                    .and_then(|e| e.into_memory())
                    .ok_or_else(|| wasmtime::Error::msg("caller has no memory export"))?;
                caller_memory
                    .write(&mut caller, caller_out_ptr, &out_buf)
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("failed to write output to caller: {}", e))
                    })?;

                // 6. Update caller's output pointer and length slots
                caller_memory
                    .write(
                        &mut caller,
                        out_ptr_ptr,
                        &(caller_out_ptr as i32).to_le_bytes(),
                    )
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("failed to write caller out_ptr: {}", e))
                    })?;
                caller_memory
                    .write(
                        &mut caller,
                        out_len_ptr,
                        &(out_buf.len() as i32).to_le_bytes(),
                    )
                    .map_err(|e| {
                        wasmtime::Error::msg(format!("failed to write caller out_len: {}", e))
                    })?;

                results[0] = wasmtime::Val::I32(0);
                Ok(())
            },
        );

        imports.push(bridge.into());
    }

    let instance =
        Instance::new(&mut store, &module, &imports).context("failed to instantiate module")?;
    Ok((store, instance))
}

/// Two zeroed i32 slots in the module's memory, for a callee to write its output's
/// address and length into.
fn slots(store: &mut Store<()>, instance: &Instance) -> Result<i32> {
    let slots = guest_alloc(store, instance, 8)?;
    guest_memory(store, instance)?.write(store, slots as usize, &[0u8; 8])?;
    Ok(slots)
}

/// The bytes the slots at `slots` point to.
fn read_slots(store: &mut Store<()>, instance: &Instance, slots: i32) -> Result<Vec<u8>> {
    let memory = guest_memory(store, instance)?;
    let mut ptr_buf = [0u8; 4];
    let mut len_buf = [0u8; 4];
    memory.read(&*store, slots as usize, &mut ptr_buf)?;
    memory.read(&*store, (slots + 4) as usize, &mut len_buf)?;
    let start = u32::from_le_bytes(ptr_buf) as usize;
    let len = u32::from_le_bytes(len_buf) as usize;
    let bytes = start
        .checked_add(len)
        .and_then(|end| memory.data(&*store).get(start..end))
        .context("the module's output is outside its memory")?;
    Ok(bytes.to_vec())
}

fn guest_memory(store: &mut Store<()>, instance: &Instance) -> Result<wasmtime::Memory> {
    instance
        .get_memory(store, "memory")
        .context("module has no memory export")
}

fn guest_alloc(store: &mut Store<()>, instance: &Instance, size: i32) -> Result<i32> {
    instance
        .get_typed_func::<i32, i32>(&mut *store, "__pack_alloc")
        .context("module has no __pack_alloc export")?
        .call(store, size)
}

/// A contract that fails traps in a function whose name says which: say that, not the
/// backtrace it is found in.
fn name_contract_failure(trap: wasmtime::Error) -> wasmtime::Error {
    let frame = trap
        .downcast_ref::<wasmtime::WasmBacktrace>()
        .and_then(|trace| trace.frames().first()?.func_name());
    match frame {
        Some(name) if name.starts_with(compiler::CONTRACT_FAILED) => anyhow!("{name}"),
        _ => trap,
    }
}

/// Call an export by the Pack ABI: `input` in, its result out.
fn call_pack(
    store: &mut Store<()>,
    instance: &Instance,
    func: &str,
    input: &pack::abi::Value,
) -> Result<pack::abi::Value> {
    let export = instance
        .get_typed_func::<(i32, i32, i32, i32), i32>(&mut *store, func)
        .with_context(|| format!("export '{func}' not found"))?;
    let in_bytes = pack::encode(input).context("failed to encode the input")?;
    let in_ptr = guest_alloc(store, instance, in_bytes.len() as i32)?;
    guest_memory(store, instance)?.write(&mut *store, in_ptr as usize, &in_bytes)?;
    let slots = slots(store, instance)?;

    let status = export
        .call(
            &mut *store,
            (in_ptr, in_bytes.len() as i32, slots, slots + 4),
        )
        .map_err(name_contract_failure)
        .with_context(|| format!("failed to invoke '{func}'"))?;
    if status != 0 {
        bail!("function '{func}' returned error status {status}");
    }
    pack::decode(&read_slots(store, instance, slots)?)
        .with_context(|| format!("failed to decode CGRF result from '{func}'"))
}

fn run_module(
    module_path: &Path,
    func: &str,
    args: &[i32],
    input: Option<&str>,
    deps: &[String],
) -> Result<()> {
    let (mut store, instance) = instantiate(module_path, deps)?;
    let func_ref = instance
        .get_func(&mut store, func)
        .with_context(|| format!("export '{}' not found", func))?;

    let ty = func_ref.ty(&store);
    let num_params = ty.params().len();

    // Check if this is a Pack ABI function (4 params: in_ptr, in_len, out_ptr_ptr, out_len_ptr)
    if num_params == 4 && args.is_empty() {
        let input = match input {
            Some(s) => pack::abi::Value::String(s.to_string()),
            None => pack::abi::Value::Tuple(vec![]),
        };
        match call_pack(&mut store, &instance, func, &input)? {
            pack::abi::Value::S32(n) => println!("{}", n),
            pack::abi::Value::S64(n) => println!("{}", n),
            pack::abi::Value::F32(n) => println!("{}", n),
            pack::abi::Value::F64(n) => println!("{}", n),
            pack::abi::Value::String(s) => println!("{}", s),
            other => println!("{:?}", other),
        }
    } else {
        // Standard calling convention
        let params: Vec<wasmtime::Val> = args.iter().map(|&n| wasmtime::Val::I32(n)).collect();
        let num_results = ty.results().len();
        let mut results = vec![wasmtime::Val::I32(0); num_results];

        func_ref
            .call(&mut store, &params, &mut results)
            .with_context(|| format!("failed to invoke '{}'", func))?;

        for result in results {
            match result {
                wasmtime::Val::I32(n) => println!("{}", n),
                wasmtime::Val::I64(n) => println!("{}", n),
                wasmtime::Val::F32(n) => println!("{}", f32::from_bits(n)),
                wasmtime::Val::F64(n) => println!("{}", f64::from_bits(n)),
                other => bail!("unsupported result type: {:?}", other),
            }
        }
    }

    Ok(())
}
