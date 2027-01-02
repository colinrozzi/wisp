//! Local host for the interpreter written in `wisp/interpreter/evaluator.wisp`.
//! One instance owns one session; evaluation itself runs entirely in Wisp/Wasm.

use std::fs::File;
use std::io::Read;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result, bail, ensure};
use pack::abi::{Value, ValueType};
use wasmtime::{Caller, Config, Engine, InstancePre, Linker, Memory, Module, Store, TypedFunc};

const FILE_LIMIT: usize = 65536;
const SOURCE_LIMIT: usize = 1024 * 1024;
/// The wasm stack the evaluator may use, as in Theater (packr-wasmtime 0.24.2).
const WASM_STACK: usize = 8 << 20;
/// The host thread a call runs on: the wasm stack plus room for host frames.
const EVAL_THREAD_STACK: usize = 16 << 20;

#[derive(Default)]
struct SourceBudget {
    bytes: usize,
    files: usize,
}

fn read_source(path: &Path) -> Result<String> {
    let file = File::open(path).with_context(|| format!("cannot open {}", path.display()))?;
    ensure!(
        file.metadata()?.is_file(),
        "not a regular source file: {}",
        path.display()
    );
    let mut bytes = Vec::new();
    file.take((FILE_LIMIT + 1) as u64).read_to_end(&mut bytes)?;
    ensure!(
        bytes.len() <= FILE_LIMIT,
        "source exceeds {FILE_LIMIT} bytes: {}",
        path.display()
    );
    String::from_utf8(bytes).with_context(|| format!("source is not UTF-8: {}", path.display()))
}

fn resolve_source(base: &str, path: &str) -> Result<PathBuf> {
    let parent = if base.is_empty() {
        Path::new(".")
    } else {
        Path::new(base)
            .parent()
            .context("source has no parent directory")?
    };
    let path = parent.join(path);
    path.canonicalize()
        .with_context(|| format!("cannot resolve {}", path.display()))
}

// Ordinary CGRF import returning Result<string, string>. Wisp performs all
// parsing, include deduplication, expansion, and evaluation.
fn source_import(
    caller: &mut Caller<'_, SourceBudget>,
    resolve: bool,
    ptr: i32,
    len: i32,
    out_ptr: i32,
    out_len: i32,
) -> Result<i32> {
    let memory = caller
        .get_export("memory")
        .and_then(|e| e.into_memory())
        .context("missing guest memory")?;
    ensure!(ptr >= 0 && len >= 0, "invalid source import buffer");
    let start = ptr as usize;
    let end = start
        .checked_add(len as usize)
        .context("source import buffer overflow")?;
    let input = pack::decode(
        memory
            .data(&*caller)
            .get(start..end)
            .context("source import buffer outside memory")?,
    )?;
    let result: Result<String> = (|| {
        if resolve {
            let Value::Tuple(args) = input else {
                bail!("resolve-path expects base and path")
            };
            let [Value::String(base), Value::String(path)] = args.as_slice() else {
                bail!("resolve-path expects two strings")
            };
            let canonical = resolve_source(base, path)?;
            Ok(canonical
                .to_str()
                .context("source path is not UTF-8")?
                .into())
        } else {
            let Value::String(path) = input else {
                bail!("read-source expects a path")
            };
            ensure!(caller.data().files < 256, "include graph exceeds 256 files");
            let text = read_source(Path::new(&path))?;
            ensure!(
                caller.data().bytes + text.len() <= SOURCE_LIMIT,
                "include graph exceeds {SOURCE_LIMIT} bytes"
            );
            caller.data_mut().bytes += text.len();
            caller.data_mut().files += 1;
            Ok(text)
        }
    })();
    let output = Value::Result {
        ok_type: ValueType::String,
        err_type: ValueType::String,
        value: result
            .map(|s| Box::new(Value::String(s)))
            .map_err(|e| Box::new(Value::String(format!("{e:#}")))),
    };
    write_result(caller, &output, out_ptr, out_len)?;
    Ok(0)
}

/// Write an import's result into guest memory, as the Pack ABI has it: the encoded
/// value in a guest allocation, its address and length in the two result slots.
fn write_result(
    caller: &mut Caller<'_, SourceBudget>,
    output: &Value,
    out_ptr: i32,
    out_len: i32,
) -> Result<()> {
    let memory = caller
        .get_export("memory")
        .and_then(|e| e.into_memory())
        .context("missing guest memory")?;
    let output = pack::encode(output)?;
    let alloc = caller
        .get_export("__pack_alloc")
        .and_then(|e| e.into_func())
        .context("missing guest allocator")?
        .typed::<i32, i32>(&*caller)?;
    let allocated = alloc.call(&mut *caller, output.len() as i32)?;
    memory.write(&mut *caller, allocated as usize, &output)?;
    memory.write(&mut *caller, out_ptr as usize, &allocated.to_le_bytes())?;
    memory.write(
        &mut *caller,
        out_len as usize,
        &(output.len() as i32).to_le_bytes(),
    )?;
    Ok(())
}

/// The Wisp standard library, built in as it is in the daemon.
const STD: &[(&str, &str)] = &[
    ("std/list.wisp", include_str!("../../std/list.wisp")),
    ("std/str.wisp", include_str!("../../std/str.wisp")),
    ("std/result.wisp", include_str!("../../std/result.wisp")),
    ("std/http.wisp", include_str!("../../std/http.wisp")),
];

/// The answer to a host call that needs Theater, which this local host does not have:
/// `(err "...")`, as from any host that lacks the interface. The one exception is
/// reading a standard library file, so `(require list "std/list.wisp")` works; require
/// finds any other file through `wisp-source`.
fn answer_without_theater(module: &str, name: &str, input: Option<Value>) -> Value {
    if (module, name) == ("theater:simple/filesystem", "read-file")
        && let Some(Value::String(path)) = input
        && let Some((_, source)) = STD.iter().find(|(p, _)| *p == path)
    {
        return Value::Result {
            ok_type: ValueType::List(Box::new(ValueType::U8)),
            err_type: ValueType::String,
            value: Ok(Box::new(Value::List {
                elem_type: ValueType::U8,
                items: source.bytes().map(Value::U8).collect(),
            })),
        };
    }
    Value::Result {
        ok_type: ValueType::Tuple(vec![]),
        err_type: ValueType::String,
        value: Err(Box::new(Value::String(format!(
            "{module} {name} is not available in the local interpreter: it needs the theater-repl daemon"
        )))),
    }
}

/// A compiled interpreter, linked and ready to instantiate. Compiling is the slow
/// part of a load; every session from one image shares that work and its Engine
/// (fuel, tail calls), but owns its Store, memory and globals, so nothing leaks
/// between sessions.
pub struct InterpreterImage {
    instance_pre: InstancePre<SourceBudget>,
}

pub struct Interpreter {
    store: Store<SourceBudget>,
    memory: Memory,
    alloc: TypedFunc<i32, i32>,
    evaluate: TypedFunc<(i32, i32, i32, i32), i32>,
}

impl InterpreterImage {
    /// Compile an interpreter package. Create sessions from it with `session`.
    pub fn load(path: impl AsRef<Path>) -> Result<Self> {
        let mut config = Config::new();
        config.wasm_tail_call(true);
        // Backstop for reader/printer work as well as evaluator execution.
        config.consume_fuel(true);
        // Each level of non-tail nesting is a real wasm frame; the evaluator's
        // 4096-deep guard needs more than the 512 KiB default (Theater uses 8 MiB).
        config.max_wasm_stack(WASM_STACK);
        let engine = Engine::new(&config)?;
        let module = Module::from_file(&engine, path)?;
        let mut linker = Linker::new(&engine);
        linker.func_wrap(
            "wisp-source",
            "resolve-path",
            |mut caller: Caller<'_, SourceBudget>,
             ptr: i32,
             len: i32,
             out_ptr: i32,
             out_len: i32| {
                source_import(&mut caller, true, ptr, len, out_ptr, out_len)
            },
        )?;
        linker.func_wrap(
            "wisp-source",
            "read-source",
            |mut caller: Caller<'_, SourceBudget>,
             ptr: i32,
             len: i32,
             out_ptr: i32,
             out_len: i32| {
                source_import(&mut caller, false, ptr, len, out_ptr, out_len)
            },
        )?;
        // Everything else the evaluator imports is Theater's, which the local host does
        // not have. Answer each call with an ordinary error, so evaluation goes on; a
        // trap would show a wasm backtrace and leave the session mid-call.
        for import in module.imports() {
            let (module_name, name) = (import.module().to_string(), import.name().to_string());
            if module_name == "wisp-source" {
                continue;
            }
            linker.func_wrap(
                import.module(),
                import.name(),
                move |mut caller: Caller<'_, SourceBudget>,
                      ptr: i32,
                      len: i32,
                      out_ptr: i32,
                      out_len: i32|
                      -> Result<i32> {
                    let input = caller
                        .get_export("memory")
                        .and_then(|e| e.into_memory())
                        .and_then(|m| {
                            let start = ptr as u32 as usize;
                            m.data(&caller).get(start..start + len as u32 as usize)
                        })
                        .and_then(|bytes| pack::decode(bytes).ok());
                    let output = answer_without_theater(&module_name, &name, input);
                    write_result(&mut caller, &output, out_ptr, out_len)?;
                    // 1: the guest frees the result, which its allocator gave us.
                    Ok(1)
                },
            )?;
        }
        Ok(Self {
            instance_pre: linker.instantiate_pre(&module)?,
        })
    }

    /// Start a fresh session: a new Store and instance of the compiled image.
    pub fn session(&self) -> Result<Interpreter> {
        let engine = self.instance_pre.module().engine();
        let mut store = Store::new(engine, SourceBudget::default());
        let instance = self.instance_pre.instantiate(&mut store)?;
        Ok(Interpreter {
            memory: instance
                .get_memory(&mut store, "memory")
                .context("interpreter has no memory")?,
            alloc: instance.get_typed_func(&mut store, "__pack_alloc")?,
            evaluate: instance.get_typed_func(&mut store, "evaluate-from")?,
            store,
        })
    }
}

impl Interpreter {
    /// Load an already compiled interpreter. Reuse this instance across inputs.
    /// To start several sessions, use `InterpreterImage`, which compiles once.
    pub fn load(path: impl AsRef<Path>) -> Result<Self> {
        InterpreterImage::load(path)?.session()
    }

    /// Return the printed value or reader/evaluator diagnostic for an input.
    /// Host/Wasm failures are returned as errors. Earlier definitions survive.
    pub fn evaluate(&mut self, source: &str) -> Result<String> {
        // Check before copying arbitrarily large input into the guest heap.
        if source.len() > 4096 {
            return Ok("error: input exceeds 4096 bytes".into());
        }
        self.evaluate_from(source, "")
    }

    /// Read a source file and expand includes relative to that file. Included
    /// files are deduplicated by canonical path within this load, including cycles.
    pub fn load_file(&mut self, path: impl AsRef<Path>) -> Result<String> {
        let path = path
            .as_ref()
            .canonicalize()
            .with_context(|| format!("cannot resolve {}", path.as_ref().display()))?;
        let source = read_source(&path)?;
        self.evaluate_from(&source, path.to_str().context("source path is not UTF-8")?)
    }

    fn evaluate_from(&mut self, source: &str, base: &str) -> Result<String> {
        *self.store.data_mut() = SourceBudget {
            bytes: source.len(),
            files: usize::from(!base.is_empty()),
        };
        // Backstop only: the evaluator's own step (20M) and nesting (4096) guards
        // fire first. Must sit above the step budget's fuel cost so the graceful
        // "step limit" error wins over a hard fuel trap; scaled with that budget.
        self.store.set_fuel(400_000_000_000)?;
        call_for_text(
            &mut self.store,
            self.memory,
            &self.alloc,
            &self.evaluate,
            &Value::Tuple(vec![
                Value::String(source.into()),
                Value::String(base.into()),
            ]),
        )
    }
}

/// Call an export with `input` by the Pack ABI and give the string it returns.
fn call_for_text<T: Send>(
    store: &mut Store<T>,
    memory: Memory,
    alloc: &TypedFunc<i32, i32>,
    export: &TypedFunc<(i32, i32, i32, i32), i32>,
    input: &Value,
) -> Result<String> {
    match call_for_value(store, memory, alloc, export, input)? {
        Value::String(text) => Ok(text),
        _ => bail!("interpreter returned a non-string value"),
    }
}

/// Call an export with `input` by the Pack ABI and give the value it returns.
fn call_for_value<T: Send>(
    store: &mut Store<T>,
    memory: Memory,
    alloc: &TypedFunc<i32, i32>,
    export: &TypedFunc<(i32, i32, i32, i32), i32>,
    input: &Value,
) -> Result<Value> {
    let input = pack::encode(input)?;
    let ptr = alloc.call(&mut *store, input.len() as i32)?;
    let slots = alloc.call(&mut *store, 8)?;
    memory.write(&mut *store, ptr as usize, &input)?;
    // Wasm runs on the calling thread's stack, which may be smaller than
    // WASM_STACK (test threads get 2 MiB), so evaluate on a thread sized for it.
    let (running, len) = (&mut *store, input.len() as i32);
    // The linked reader returns a recursive tree. Decode it on the same
    // stack so nested programs don't exhaust a small caller's stack.
    std::thread::scope(|s| {
        std::thread::Builder::new()
            .stack_size(EVAL_THREAD_STACK)
            .spawn_scoped(s, || {
                let status = export.call(&mut *running, (ptr, len, slots, slots + 4))?;
                read_output(running, memory, slots, status)
            })?
            .join()
            .map_err(|_| anyhow::anyhow!("evaluator thread panicked"))?
    })
}

fn read_output<T>(store: &Store<T>, memory: Memory, slots: i32, status: i32) -> Result<Value> {
    ensure!(status == 0, "interpreter ABI returned status {status}");
    let mut pointer_and_length = [0; 8];
    memory.read(store, slots as usize, &mut pointer_and_length)?;
    let ptr = u32::from_le_bytes(pointer_and_length[..4].try_into()?) as usize;
    let len = u32::from_le_bytes(pointer_and_length[4..].try_into()?) as usize;
    let end = ptr.checked_add(len).context("invalid output length")?;
    let bytes = memory
        .data(store)
        .get(ptr..end)
        .context("interpreter output outside memory")?;
    Ok(pack::decode(bytes)?)
}

/// A package of the interpreter's that only looks at source text: it evaluates nothing and
/// has no host to call. Each call gets an instance of its own.
struct SourcePackage {
    module: Module,
}

impl SourcePackage {
    fn from_wasm(wasm: &[u8]) -> Result<Self> {
        let mut config = Config::new();
        config.wasm_tail_call(true);
        config.max_wasm_stack(WASM_STACK);
        let engine = Engine::new(&config)?;
        Ok(Self {
            module: Module::from_binary(&engine, wasm)?,
        })
    }

    /// What `export` gives for `source`.
    fn call(&self, export: &str, source: &str) -> Result<Value> {
        self.call_value(export, &Value::String(source.into()))
    }

    fn call_value(&self, export: &str, input: &Value) -> Result<Value> {
        self.session()?.call(export, input)
    }

    fn session(&self) -> Result<FrontendSession> {
        let mut store = Store::new(self.module.engine(), ());
        let instance = Linker::new(self.module.engine()).instantiate(&mut store, &self.module)?;
        Ok(FrontendSession { store, instance })
    }
}

/// One module graph gets a fresh expander and retains definition environments
/// only until the graph has been lowered.
pub(crate) struct FrontendSession {
    store: Store<()>,
    instance: wasmtime::Instance,
}

impl FrontendSession {
    pub(crate) fn call(&mut self, export: &str, input: &Value) -> Result<Value> {
        let store = &mut self.store;
        let memory = self
            .instance
            .get_memory(&mut *store, "memory")
            .context("package has no memory")?;
        let alloc = self.instance.get_typed_func(&mut *store, "__pack_alloc")?;
        let export = self.instance.get_typed_func(&mut *store, export)?;
        call_for_value(store, memory, &alloc, &export, input)
    }
}

/// The source checker (`wisp/interpreter/check.wisp`), compiled: the reader a session
/// uses, and the search for recursive calls that nest.
pub struct Checker(SourcePackage);

impl Checker {
    /// Load a compiled checker package from its bytes.
    pub fn from_wasm(wasm: &[u8]) -> Result<Self> {
        SourcePackage::from_wasm(wasm).map(Self)
    }

    /// The findings in one file's text, each a line that starts `error: ` (it can't be
    /// read, so nothing after that place was checked) or `warning: `.
    pub fn check(&self, source: &str) -> Result<Vec<String>> {
        match self.0.call("check", source)? {
            Value::String(text) => Ok(text.lines().map(String::from).collect()),
            _ => bail!("checker returned a non-string value"),
        }
    }
}

/// The session's reader (`wisp/interpreter/read-module.wisp`), compiled, which the compiler
/// reads Wisp with.
pub(crate) struct SourceReader(SourcePackage);

impl SourceReader {
    pub(crate) fn session(&self) -> Result<FrontendSession> {
        self.0.session()
    }

    pub(crate) fn from_wasm(wasm: &[u8]) -> Result<Self> {
        SourcePackage::from_wasm(wasm).map(Self)
    }

    /// `read-source`'s answer: the text's forms, or why it can't be read.
    pub(crate) fn read(&self, source: &str) -> Result<Value> {
        self.0.call("read-source", source)
    }

    /// `unknown-name`'s answer: why compiled code can't use `name`, or "" if it can.
    pub(crate) fn unknown_name(&self, name: &str) -> Result<String> {
        match self.0.call("unknown-name", name)? {
            Value::String(why) => Ok(why),
            _ => bail!("reader returned a non-string value"),
        }
    }
}
