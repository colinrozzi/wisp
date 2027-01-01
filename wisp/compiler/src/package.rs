use crate::{contract, emit, read::Form};
use std::path::{Path, PathBuf};

/// Compiled Wisp (docs/changes/WISP-COMPILER.md, M2): the Granite source for a Wisp module
/// and the modules it requires, over the runtime at `runtime`; requires resolve under
/// `roots`. The caller adds the exports.
pub fn emit_wisp_module(entry: &Path, roots: &[PathBuf], runtime: &Path) -> Result<String, String> {
    emit::emit_wisp(entry, roots, runtime)
}

/// A compiled Wisp module, ready for a bundle: the package's Granite source, the module's
/// name, its contracted provides (each an export `wisp:module/<module>.<name>`, plus
/// `steps-used`), and the actor-side callers for compiled.wisp.
pub struct WispPackage {
    pub source: String,
    pub module: String,
    pub provides: Vec<String>,
    pub callers: String,
    /// the records it provides, as runtime values of their `(record ...)` forms
    pub records: Vec<String>,
    /// the records its contracts name that a module it requires declares: declared where
    /// it is registered, so a value of one has a type there, but not provided
    pub types: Vec<String>,
    /// the modules it embeds (everything the entry requires, transitively; not the entry)
    pub embedded: Vec<EmbeddedModule>,
    /// the modules it shares with interpreted code (one copy per module), registered too
    pub shared: Vec<PackagedModule>,
}

/// A module a package embeds: its name, its file, and whether it keeps state (a vector or
/// map at top level, `WispModule::stateful`). A bundle that also loads a stateful one
/// interpreted, or embeds it in a second package, would run two copies of its state.
pub struct EmbeddedModule {
    pub name: String,
    pub path: PathBuf,
    pub stateful: bool,
}

/// The modules compiling `entry` would embed (everything it requires, transitively; not
/// the entry), so a bundle can plan which to share before it compiles (see [`wisp_package`]).
pub fn wisp_embedded(
    entry: &Path,
    roots: &[PathBuf],
    runtime: &Path,
) -> Result<Vec<EmbeddedModule>, String> {
    Ok(embedded_modules(&emit::load_modules(
        entry, roots, runtime,
    )?))
}

fn embedded_modules(modules: &[emit::WispModule]) -> Vec<EmbeddedModule> {
    // load_modules always places the entry last.
    modules[..modules.len() - 1]
        .iter()
        .map(|d| EmbeddedModule {
            stateful: d.stateful(),
            name: d.name.clone(),
            path: d.path.clone(),
        })
        .collect()
}

/// One module a package registers with the interpreter: the entry, or a module it shares
/// (one copy per module): its name, contracted provides, the records it provides and the
/// required modules' records its contracts name.
pub struct PackagedModule {
    pub module: String,
    pub provides: Vec<String>,
    pub records: Vec<String>,
    pub types: Vec<String>,
}

/// Compile `entry` for a bundle (see [`WispPackage`]). `shared` names modules the entry
/// requires that the bundle also loads interpreted: the package exports them too, and the
/// interpreter's require binds to the package, so their state is one copy.
pub fn wisp_package(
    entry: &Path,
    roots: &[PathBuf],
    runtime: &Path,
    shared: &[String],
) -> Result<WispPackage, String> {
    let all = emit::load_modules(entry, roots, runtime)?;
    let m = all.last().ok_or("empty module graph")?;
    if m.contracts.is_empty() {
        return Err(format!(
            "{}: a compiled module provides with (contract-out ...)",
            m.name
        ));
    }
    m.check_exports()?;
    let source = emit::emit_wisp_shared(&all, runtime, shared)?;
    let mut callers = String::new();
    let mut declared = std::collections::BTreeSet::new();
    let (entry_callers, entry_module) = packaged(m, &all)?;
    let mut push_callers = |text: String| {
        for line in text.lines() {
            // a record declared once, though several modules' contracts name it
            if line.starts_with("(record ") && !declared.insert(line.to_string()) {
                continue;
            }
            callers.push_str(line);
            callers.push('\n');
        }
    };
    push_callers(entry_callers);
    let mut shared_modules = Vec::new();
    for name in shared {
        let sm = all.iter().find(|d| &d.name == name).ok_or_else(|| {
            format!("shared module {name} isn't among the modules the entry requires")
        })?;
        let (c, pm) = packaged(sm, &all)?;
        push_callers(c);
        shared_modules.push(pm);
    }
    let embedded = embedded_modules(&all);
    Ok(WispPackage {
        embedded,
        records: entry_module.records,
        types: entry_module.types,
        source,
        module: entry_module.module,
        provides: entry_module.provides,
        callers,
        shared: shared_modules,
    })
}

/// A module's actor-side callers (its steps import, its records, a caller per contracted
/// provide) and its registration.
fn packaged(
    m: &emit::WispModule,
    modules: &[emit::WispModule],
) -> Result<(String, PackagedModule), String> {
    let mut callers = contract::steps_import(&m.name);
    callers.push_str(&contract::start_caller(&m.name));
    let visible = emit::visible_records(m, modules);
    callers.push_str(&contract::records_decl(&m.name, &visible, &m.contracts)?);
    for (name, contract) in &m.contracts {
        callers.push('\n');
        callers.push_str(&contract::contract_caller(
            &m.name, &visible, name, contract,
        )?);
    }
    // what the reader gives for (record NAME (field type) ...)
    let sym = |n: &str| format!("(symbol \"{n}\")");
    let seq = |items: Vec<String>| {
        let mut l = String::from("(list-new value)");
        for i in items {
            l = format!("(list-push {l} {i})");
        }
        format!("(sequence {l})")
    };
    let mut records = Vec::new();
    for (rname, fields) in m.records.iter().filter(|(n, _)| m.provides.contains(n)) {
        let mut form = vec![sym("record"), sym(rname)];
        for (f, t) in fields {
            form.push(seq(vec![sym(f), emit::schema_value(t)?]));
        }
        records.push(seq(form));
    }
    let mut types = Vec::new();
    for (owner, rname, fields) in &visible {
        if owner == &m.name && m.provides.contains(rname) {
            continue;
        }
        let reference = Form::Home {
            name: rname.clone(),
            module: owner.clone(),
        };
        let mut form = vec![sym("record"), emit::schema_value(&reference)?];
        for (f, t) in fields {
            form.push(seq(vec![sym(f), emit::schema_value(t)?]));
        }
        types.push(seq(form));
    }
    Ok((
        callers,
        PackagedModule {
            module: m.name.clone(),
            provides: m.contracts.iter().map(|(n, _)| n.clone()).collect(),
            records,
            types,
        },
    ))
}

/// The compiled.wisp a bundle builds the interpreter with: each package's callers, which
/// modules are compiled and what they provide, and package-call's dispatch.
pub fn compiled_wisp_file(packages: &[WispPackage]) -> String {
    let mut out = String::from(
        ";; Generated by theater-repl bundle --compile (compiled Wisp, M2): this build's compiled\n;; modules. The interpreter's default compiled.wisp names none.\n\n",
    );
    for p in packages {
        out.push_str(&p.callers);
        out.push('\n');
    }
    let quote = |s: &str| format!("\"{}\"", s.replace('\\', "\\\\").replace('"', "\\\""));
    // every module registered: each package's entry, then the modules it shares
    let regs: Vec<PackagedModule> = packages
        .iter()
        .flat_map(|p| {
            std::iter::once(PackagedModule {
                module: p.module.clone(),
                provides: p.provides.clone(),
                records: p.records.clone(),
                types: p.types.clone(),
            })
            .chain(p.shared.iter().map(|m| PackagedModule {
                module: m.module.clone(),
                provides: m.provides.clone(),
                records: m.records.clone(),
                types: m.types.clone(),
            }))
        })
        .collect();
    // each stateful module a package embeds but doesn't share: require refuses to load it
    // interpreted (a source read at run time, which the bundle couldn't plan for)
    let mut held = String::new();
    let mut n_held = 0;
    for p in packages {
        for e in p.embedded.iter().filter(|e| e.stateful) {
            if p.shared.iter().any(|m| m.module == e.name) {
                continue;
            }
            held.push_str(&format!(
                "    (if (string=? name {}) {}\n",
                quote(&e.name),
                quote(&p.module)
            ));
            n_held += 1;
        }
    }
    out.push_str(&format!(
        "(fn compiled-module-embedded ((name string)) string\n{held}    \"\"{})\n\n",
        ")".repeat(n_held)
    ));
    let packages = &regs;
    // each registered module's start, which require runs when it binds the module (0330)
    let mut table = String::new();
    for p in packages {
        table.push_str(&format!(
            "    (if (string=? name {}) (wisp-start--{})\n",
            quote(&p.module),
            contract::module_ident(&p.module)
        ));
    }
    out.push_str(&format!(
        "(fn compiled-module-start ((name string)) value\n{table}    (nil){})\n\n",
        ")".repeat(packages.len())
    ));
    let mut table = String::new();
    for p in packages {
        let mut list = String::from("(list-new string)");
        for f in &p.provides {
            list = format!("(list-push {list} {})", quote(f));
        }
        table.push_str(&format!(
            "    (if (string=? name {}) {list}\n",
            quote(&p.module)
        ));
    }
    let closing = ")".repeat(packages.len());
    out.push_str(&format!(
        "(fn compiled-module-exports ((name string)) (list string)\n{table}    (list-new string){closing})\n\n"
    ));
    let mut table = String::new();
    for p in packages {
        let mut list = String::from("(list-new value)");
        for r in &p.records {
            list = format!("(list-push {list} {r})");
        }
        table.push_str(&format!(
            "    (if (string=? name {}) {list}\n",
            quote(&p.module)
        ));
    }
    out.push_str(&format!(
        "(fn compiled-module-records ((name string)) (list value)\n{table}    (list-new value){closing})\n\n"
    ));
    let mut table = String::new();
    for p in packages {
        let mut list = String::from("(list-new value)");
        for r in &p.types {
            list = format!("(list-push {list} {r})");
        }
        table.push_str(&format!(
            "    (if (string=? name {}) {list}\n",
            quote(&p.module)
        ));
    }
    out.push_str(&format!(
        "(fn compiled-module-types ((name string)) (list value)\n{table}    (list-new value){closing})\n\n"
    ));
    let mut dispatch = String::new();
    let mut n = 0;
    for p in packages {
        for f in &p.provides {
            let tag = format!(
                "{}--{}",
                p.module
                    .chars()
                    .map(|c| if c.is_ascii_alphanumeric() || c == '-' {
                        c
                    } else {
                        '_'
                    })
                    .collect::<String>(),
                f.chars()
                    .map(|c| if c.is_ascii_alphanumeric() || c == '-' {
                        c
                    } else {
                        '_'
                    })
                    .collect::<String>()
            );
            dispatch.push_str(&format!(
                "    (if (string=? qualified {}) (wisp-call--{tag} args)\n",
                quote(&format!("{}/{f}", p.module))
            ));
            n += 1;
        }
    }
    out.push_str(&format!(
        "(fn package-call ((qualified string) (args (list value))) value\n{dispatch}    (failure (string-append \"no compiled module provides \" qualified)){})\n",
        ")".repeat(n)
    ));
    out
}
