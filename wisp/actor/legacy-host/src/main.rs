use anyhow::{Context, Result};
use clap::{Parser, Subcommand};
use serde_json::{Value, json};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::Instant;
use theater::messages::TheaterCommand;
use tokio::io::{AsyncReadExt, AsyncWriteExt, BufReader};
use tokio::sync::Mutex;
use wisp_interpreter_actor::{
    Evaluation, MANIFEST, Runtime, SessionEnded, resolve, sessions::Note, short_id,
    source::SourceBundle, transport,
};

mod boot;
mod check;
mod inspect;
mod owner;
mod project;

use owner::Owner;
use project::Project;

/// The actor built into the binary (compiled by build.rs). A released
/// theater-repl is self-contained: it carries its own actor + bundle.
const EMBEDDED_WASM: &[u8] = include_bytes!(concat!(env!("OUT_DIR"), "/actor.wasm"));
/// The immutable source bundle served to the guest for relative `(include …)`.
const EMBEDDED_SOURCES: &str =
    include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/../sources.json"));
/// The Wisp standard library (`wisp/std/`), served as `(require list "std/list.wisp")`
/// on every daemon, whatever its filesystem root.
const STD_SOURCES: &[(&str, &str)] = &[
    (
        "std/list.wisp",
        include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/../../std/list.wisp")),
    ),
    (
        "std/str.wisp",
        include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/../../std/str.wisp")),
    ),
    (
        "std/result.wisp",
        include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../std/result.wisp"
        )),
    ),
    (
        "std/http.wisp",
        include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/../../std/http.wisp")),
    ),
];

const VERSION: &str = env!("THEATER_REPL_VERSION");

#[derive(Parser)]
#[command(
    name = "theater-repl",
    version = VERSION,
    about = "A live Wisp REPL that drives and observes a Theater runtime"
)]
struct Args {
    /// Load the actor, manifest, and source bundle from this directory instead of
    /// the copies built into the binary (for hacking on the REPL itself).
    #[arg(long, global = true)]
    actor_dir: Option<PathBuf>,
    /// JSON object mapping bundle paths to source strings; replaces the built-in bundle, except
    /// that the standard library (std/*) stays unless this file has its own entry for that path.
    #[arg(long, global = true)]
    bundle: Option<PathBuf>,
    /// Path to a theater-repl config file (TOML). Without one, a project's
    /// .theater-repl.toml is the config. In a folder with none, it is the user's
    /// (~/.config/theater-repl/config.toml), if there is one, with the folder as the
    /// filesystem root. With -p, it is the user's as it stands, and with no root there
    /// the filesystem is an ephemeral sandbox. Only `serve` and `repl` use it.
    #[arg(long, global = true)]
    config: Option<PathBuf>,
    /// Which daemon to talk to (loopback port). Resolves: this flag, then
    /// $THEATER_REPL_PORT, then the project's (the folder of the nearest
    /// .theater-repl.toml going up from the current one, else the current folder). With
    /// the flag or the variable, the folder and its file aren't used at all.
    #[arg(short = 'p', long, global = true)]
    port: Option<u16>,
    #[command(subcommand)]
    command: Option<Command>,
}

#[derive(Subcommand)]
enum Command {
    /// Run the daemon: a Theater runtime that holds sessions (default). It runs in this
    /// terminal and ends with it, or on Ctrl-C or `down`; its sessions end with it.
    Serve {
        /// For a program that starts the daemon as its child and owns it: the daemon ends
        /// when its stdin does. It writes one line to stdout, {"port":N,"log":"PATH"} once
        /// it listens, or {"error":"..."}. If the project's port is taken it uses a free
        /// one, so each owner has a daemon of its own.
        #[arg(long)]
        owned: bool,
    },
    /// Spawn an interpreter actor (a session) named NAME and print its id. A NAME that is
    /// already running is left as it is and its id printed (with -p, that is an error).
    New {
        name: Option<String>,
        /// Start this session from the actor this manifest names, instead of the
        /// daemon's default. Other sessions are not affected.
        #[arg(long)]
        manifest: Option<PathBuf>,
    },
    /// Change the actor that later `new` sessions start from. Running sessions keep
    /// theirs. The daemon tries the actor first and keeps the old default if it fails.
    #[command(group = clap::ArgGroup::new("target").required(true))]
    SetDefault {
        /// Manifest of the new default actor.
        #[arg(group = "target")]
        manifest: Option<PathBuf>,
        /// Go back to the actor the daemon started with.
        #[arg(long, group = "target")]
        reset: bool,
    },
    /// List every interpreter actor in the runtime.
    List,
    /// Evaluate a form in a session, by name or id. FORM may be omitted or "-" to
    /// read stdin. Without -p, the session may be omitted too: `eval -` and
    /// `eval '(f 1)'` use the project's.
    /// A string result prints raw (its text, real newlines); other values print
    /// as Wisp. For scripts, parse --literal output.
    Eval {
        id: Option<String>,
        form: Option<String>,
        /// Print every result as a Wisp literal, strings quoted and escaped.
        #[arg(short, long)]
        literal: bool,
    },
    /// Print a session's trigger firings (on-tick, on-message, …) since this
    /// reader's cursor, then move the cursor past them. Reading removes nothing:
    /// other readers (follow, wait, the session's own poll-events) still see
    /// them. Prints "handler: result" per firing, a string result raw. For
    /// scripts, parse --full output.
    Read {
        id: Option<String>,
        #[command(flatten)]
        from: ReadFrom,
    },
    /// Stream a session's firings until Ctrl-C (same format as read), resuming
    /// from where the last follow with this cursor stopped.
    Follow {
        id: Option<String>,
        #[command(flatten)]
        from: ReadFrom,
        /// Start at the newest firing: skip what is already buffered.
        #[arg(long)]
        from_now: bool,
    },
    /// Wait until the session has a firing after this cursor, print every one
    /// there is, move the cursor past them, and exit. The wake-on-message
    /// monitor: run it in the background and start it again after each wake.
    /// Nothing it did not print is acknowledged, so nothing is lost.
    Wait {
        id: Option<String>,
        #[command(flatten)]
        from: ReadFrom,
        /// Give up after this many seconds: exit 2 with nothing printed.
        #[arg(long)]
        timeout: Option<u64>,
    },
    /// List a session's event cursors: NAME, the seq it has acknowledged, how
    /// many firings it is behind, and how many `wait`s (or follows) are parked on
    /// it now. A running wake-on-message monitor shows as WAITING 1 on `wait`.
    Cursors { id: Option<String> },
    /// Print, as JSON, the daemon and session a command here means: the project's folder,
    /// its port and its default session ("dir" and "session" are null when a port was
    /// given outright). For a program that speaks the daemon's
    /// protocol itself. The daemon needn't be running.
    Project,
    /// Show a session (with id) or the daemon (without).
    Status { id: Option<String> },
    /// What a session runs and how it is doing: start file and the sha256 of
    /// every .wisp file it read, version, uptime, busy, messages in/out per
    /// minute, errors, timers, sockets, heap and steps. Answered by the daemon,
    /// so a busy session still reports (only heap and steps need the session).
    /// Without an id, one line per session with the actor that spawned it,
    /// then one per actor that isn't wisp (any actor's id works here and in
    /// chain-tail). Counts and hashes only.
    Inspect { id: Option<String> },
    /// A session's newest host calls (the daemon keeps 64), with arguments
    /// and results in short: strings cut, bytes only counted, query strings
    /// and paths under private/ redacted. --kind picks
    /// fs, tcp, http, timer, msg or process.
    ChainTail {
        id: Option<String>,
        /// At most this many calls.
        #[arg(short, default_value_t = 20)]
        n: usize,
        #[arg(long)]
        kind: Option<String>,
    },
    /// Stop a session's actor and reclaim its heap. A boot-list service stopped
    /// this way stays stopped until `start`.
    Stop { id: String },
    /// Show each boot-list service: state, restarts, session, last death.
    Services,
    /// Start a boot-list service that is stopped, exited, or given up, with a
    /// fresh restart limit.
    Start { name: String },
    /// Stop the daemon itself: end all sessions and exit (frees the port).
    Down,
    /// Interactive stdin/stdout prompt against a private session (for a human).
    Repl,
    /// Print the installed version.
    Version,
    /// Check Wisp files without running them, with the reader sessions use. An error:
    /// the file can't be read (unbalanced parentheses, a bad string). A warning: a
    /// function calls itself, or a function that calls it back, so that each call
    /// nests, which works on short lists and fails past 4096 levels; a tail call with
    /// an accumulator loops instead. Prints nothing and exits 0 when there is nothing
    /// to say; exits 1 if there is an error, not for warnings. Needs no daemon.
    Check {
        /// Wisp files, or directories to search for *.wisp.
        #[arg(required = true)]
        paths: Vec<PathBuf>,
    },
    /// Build a bundled package (0290): this release's Wisp actor with FILE...
    /// (paths under ROOT, embedded under those same paths) built into its wasm,
    /// plus the standard library unless ROOT has its own std/ files. Writes
    /// OUT.wisp (the generated source) and OUT.wasm. Needs no daemon.
    ///
    /// With --manifest M (0305): the package imports exactly the interfaces M's
    /// [[handler]] types grant, every other verb answers 'not granted', and it
    /// exports no evaluate unless --evaluate. Without it: every import, and evaluate.
    ///
    /// With --compile F (one of FILE..., repeatable): the module F is compiled to a package
    /// and composed in (compiled Wisp, docs/changes/WISP-COMPILER.md): require of it binds
    /// its contracted provides to the package. F must provide with (contract-out ...).
    /// `--compile F=iface,iface` lists the host interfaces its package may import (M3; none
    /// otherwise, granite-crypto aside): the build refuses a package importing any other, or
    /// one the manifest doesn't grant.
    Bundle {
        out: PathBuf,
        root: PathBuf,
        #[arg(required = true)]
        files: Vec<String>,
        #[arg(long)]
        manifest: Option<PathBuf>,
        #[arg(long)]
        evaluate: bool,
        #[arg(long)]
        compile: Vec<String>,
    },
    /// Download the latest release and replace this binary in place.
    Upgrade,
}

/// Where a reader (read, follow, wait) starts, and how it prints.
#[derive(clap::Args)]
struct ReadFrom {
    /// Read after this cursor. Each verb has its own by default (read, follow,
    /// wait), so they never take firings from each other.
    #[arg(long, conflicts_with = "after")]
    cursor: Option<String>,
    /// Read the firings after seq N, without a cursor (nothing is acknowledged).
    /// --after 0 shows everything still buffered.
    #[arg(long)]
    after: Option<u64>,
    /// Read without acknowledging: the cursor does not move.
    #[arg(long)]
    peek: bool,
    /// Print the Wisp list (next lost (seq handler result) ...), with
    /// (seq handler event result) for an unhandled firing.
    #[arg(long)]
    full: bool,
}

impl ReadFrom {
    /// The cursor to read and acknowledge, unless --after names a seq instead.
    fn cursor(&self, default: &str) -> Option<String> {
        match self.after {
            Some(_) => None,
            None => Some(self.cursor.clone().unwrap_or_else(|| default.to_string())),
        }
    }
}

#[tokio::main]
async fn main() -> Result<()> {
    let args = Args::parse();
    // Env-filtered logs (RUST_LOG=...), so the daemon's Theater/handler activity
    // is visible. Without RUST_LOG, only errors; at the REPL's prompt nothing, as
    // it says itself what went wrong.
    let default = match args.command {
        Some(Command::Repl) => "off",
        _ => "error",
    };
    let _ = tracing_subscriber::fmt()
        .with_env_filter(
            tracing_subscriber::EnvFilter::try_from_default_env()
                .unwrap_or_else(|_| tracing_subscriber::EnvFilter::new(default)),
        )
        .with_writer(std::io::stderr)
        .try_init();
    match args.command.unwrap_or(Command::Serve { owned: false }) {
        Command::Serve { owned } => {
            let mut owner = owned.then(Owner::take).transpose()?;
            let served = async {
                let (port, project) = which_daemon(args.port)?;
                let whose = project.as_ref().map(|p| (p.name(), p.marker()));
                serve(
                    load(&args.actor_dir, &args.bundle)?,
                    load_config(&args.config, project)?,
                    port,
                    whose,
                    &mut owner,
                )
                .await
            }
            .await;
            if let (Some(owner), Err(error)) = (&mut owner, &served) {
                owner.failed(error);
            }
            served
        }
        Command::Repl => {
            let (_, project) = which_daemon(args.port)?;
            repl(
                load(&args.actor_dir, &args.bundle)?,
                load_config(&args.config, project)?,
            )
            .await
        }
        Command::Version => {
            println!("{VERSION}");
            Ok(())
        }
        Command::Bundle {
            out,
            root,
            files,
            manifest,
            evaluate,
            compile,
        } => {
            let compile: Vec<_> = compile
                .iter()
                .map(|c| wisp_interpreter_actor::bundle::CompiledModule::parse(c))
                .collect();
            if let Some(missing) = compile.iter().find(|c| !files.contains(&c.path)) {
                anyhow::bail!("--compile {}: not one of the bundle's files", missing.path);
            }
            let shape = match &manifest {
                Some(path) => {
                    let text = std::fs::read_to_string(path)
                        .with_context(|| format!("reading {}", path.display()))?;
                    let parsed = theater::ManifestConfig::from_toml_str(&text)
                        .with_context(|| format!("parsing {}", path.display()))?;
                    let types: Vec<String> = parsed
                        .handlers
                        .iter()
                        .map(|h| h.type_name().to_string())
                        .collect();
                    wisp_interpreter_actor::bundle::Shape::for_handlers(&types, evaluate)?
                }
                None => wisp_interpreter_actor::bundle::Shape::whole(),
            };
            let shape = wisp_interpreter_actor::bundle::Shape { compile, ..shape };
            let mut sources = wisp_interpreter_actor::bundle::std_built_in();
            for file in &files {
                let text = std::fs::read_to_string(root.join(file))
                    .with_context(|| format!("reading {}", root.join(file).display()))?;
                sources.insert(file.clone(), text);
            }
            let wasm = wisp_interpreter_actor::bundle::build_built_in(&sources, &out, &shape)?;
            println!("{} ({} sources, {VERSION})", wasm.display(), sources.len());
            Ok(())
        }
        Command::Upgrade => upgrade(),
        Command::Check { paths } => {
            if !check::run(&paths)? {
                std::process::exit(1);
            }
            Ok(())
        }
        client => {
            let (port, project) = which_daemon(args.port)?;
            if let Some(project) = &project
                && !matches!(client, Command::Project)
            {
                project.running().await?;
            }
            run_client(client, port, project).await
        }
    }
}

/// The daemon a command means, and the project it is in. `-p` and
/// $THEATER_REPL_PORT name a daemon outright, and only then there is no project.
fn which_daemon(flag: Option<u16>) -> Result<(u16, Option<Project>)> {
    if let Some(port) = flag {
        return Ok((port, None));
    }
    if let Some(value) = std::env::var_os("THEATER_REPL_PORT") {
        let port = value
            .to_str()
            .and_then(|value| value.parse().ok())
            .with_context(|| format!("$THEATER_REPL_PORT is no port: {value:?}"))?;
        // Left over in a shell, it would quietly send a project's commands elsewhere.
        if let Some(file) = std::env::current_dir()
            .ok()
            .and_then(|cwd| project::find(&cwd))
        {
            eprintln!(
                "theater-repl: using port {port} from $THEATER_REPL_PORT, not the project's {}",
                file.display()
            );
        }
        return Ok((port, None));
    }
    let project = Project::here()?;
    Ok((project.port, Some(project)))
}

/// Re-run the installer, targeting this binary's own location so the running
/// `theater-repl` is replaced in place with the latest published release.
fn upgrade() -> Result<()> {
    let exe = std::env::current_exe()?;
    let dir = exe.parent().context("binary has no parent directory")?;
    eprintln!("current version: {VERSION}");
    eprintln!("upgrading {} ...", exe.display());
    let status = std::process::Command::new("sh")
        .arg("-c")
        .arg("curl -fsSL https://raw.githubusercontent.com/colinrozzi/wisp/main/install.sh | sh")
        .env("THEATER_REPL_BIN", dir)
        .status()
        .context("running the installer (is curl installed?)")?;
    anyhow::ensure!(status.success(), "upgrade failed");
    Ok(())
}

// ---- actor artifacts ------------------------------------------------------

/// An actor a session can start from: a manifest and the wasm package it names.
/// `origin` says where it came from, for `list`/`status`.
#[derive(Clone)]
struct ActorSource {
    manifest: theater::ManifestConfig,
    wasm: Arc<Vec<u8>>,
    origin: String,
}

impl ActorSource {
    fn built_in() -> Result<Self> {
        Ok(Self {
            manifest: theater::ManifestConfig::from_toml_str(MANIFEST)?,
            wasm: Arc::new(EMBEDDED_WASM.to_vec()),
            origin: format!("built-in {VERSION}"),
        })
    }

    /// Read a manifest and the package it names, resolved against the manifest's
    /// directory (so `package = "./actor.wasm"` means the file beside it), or
    /// `package = "built-in"` for this daemon's own interpreter.
    fn from_manifest(path: &Path) -> Result<Self> {
        let text = std::fs::read_to_string(path)
            .with_context(|| format!("reading manifest {}", path.display()))?;
        let manifest = theater::ManifestConfig::from_toml_str(&text)
            .with_context(|| format!("parsing manifest {}", path.display()))?;
        if manifest.package == boot::BUILT_IN_PACKAGE {
            return Ok(Self {
                manifest,
                wasm: Arc::new(EMBEDDED_WASM.to_vec()),
                origin: format!("{} (built-in {VERSION})", path.display()),
            });
        }
        let package = path
            .parent()
            .unwrap_or(Path::new("."))
            .join(&manifest.package);
        let wasm = std::fs::read(&package)
            .with_context(|| format!("reading package {} (is it built?)", package.display()))?;
        Ok(Self {
            manifest,
            wasm: Arc::new(wasm),
            origin: path.display().to_string(),
        })
    }
}

struct Loaded {
    actor: ActorSource,
    bundle_json: String,
}

/// Where the actor comes from: the built-in copies, or `--actor-dir` on disk.
fn load(actor_dir: &Option<PathBuf>, bundle: &Option<PathBuf>) -> Result<Loaded> {
    let (actor, mut bundle_json) = match actor_dir {
        Some(dir) => (
            ActorSource::from_manifest(&dir.join("manifest.toml"))?,
            std::fs::read_to_string(dir.join("sources.json"))?,
        ),
        None => (ActorSource::built_in()?, EMBEDDED_SOURCES.to_string()),
    };
    if let Some(path) = bundle {
        bundle_json = std::fs::read_to_string(path)
            .with_context(|| format!("reading bundle {}", path.display()))?;
    }
    Ok(Loaded { actor, bundle_json })
}

// ---- config ---------------------------------------------------------------

/// theater-repl config (TOML). It grants the REPL actor's filesystem capability —
/// a root directory it may read/write, the human's slice of the actor manifest —
/// and the hosts its http-client may reach (`[http]`), says which actors may call it
/// (`[rpc]`), names the directory of signing
/// keys the daemon holds for it (`[keys]`), gives its TCP listeners a certificate
/// (`[tcp.server_tls]`), and lists the services `serve` starts and keeps running (`[[service]]`, see
/// `boot`). A project's file (see `project`) is one too, and may also have `port` and
/// `session`.
#[derive(Debug, Default, serde::Deserialize)]
#[serde(default, deny_unknown_fields)]
struct ReplConfig {
    port: Option<u16>,
    session: Option<String>,
    filesystem: FilesystemConfig,
    http: Option<HttpConfig>,
    keys: Option<KeysConfig>,
    tcp: Option<TcpConfig>,
    rpc: Option<RpcConfig>,
    inspect: Option<InspectConfig>,
    podman: Option<PodmanConfig>,
    #[serde(rename = "service")]
    services: Vec<boot::ServiceConfig>,
    /// What to say at start about how the config was used.
    #[serde(skip)]
    note: Option<String>,
}

#[derive(Debug, serde::Deserialize)]
#[serde(default, deny_unknown_fields)]
struct FilesystemConfig {
    /// The directory the REPL's filesystem capability is rooted at. A leading `~/`
    /// expands to $HOME. Absent → an ephemeral sandbox (the historical behavior).
    root: Option<PathBuf>,
    read: bool,
    write: bool,
}

impl Default for FilesystemConfig {
    fn default() -> Self {
        Self {
            root: None,
            read: true,
            write: true,
        }
    }
}

/// `[http]`: the hosts the REPL's http-client capability may reach (exact host
/// match, no port or wildcard). No section keeps the built-in default list; a
/// section with no `allowed_hosts` allows none.
#[derive(Debug, Default, serde::Deserialize)]
#[serde(default, deny_unknown_fields)]
struct HttpConfig {
    allowed_hosts: Vec<String>,
}

/// `[keys]`: the directory theater:simple/keys keeps keys in (`<name>.key`,
/// `<name>.p256`, `<name>.x25519`). No section: the key verbs return an error.
#[derive(Debug, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct KeysConfig {
    dir: PathBuf,
}

/// `[rpc]`: which actors may `call` a session, and the actors it spawns, unless their
/// manifests say: "any", "spawner", "children" or an actor id, as in a manifest's rpc
/// block. No section: any actor. `callers = []` is no actor, only the daemon (its CLI)
/// and an actor's own spawner.
#[derive(Debug, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct RpcConfig {
    callers: Vec<String>,
}

impl RpcConfig {
    /// Theater takes any text here and lets in nobody it doesn't name, so a
    /// misspelled caller would show only as refused calls.
    fn validate(&self) -> Result<()> {
        for caller in &self.callers {
            if !matches!(caller.as_str(), "any" | "spawner" | "children")
                && caller.parse::<theater::id::TheaterId>().is_err()
            {
                anyhow::bail!(
                    "[rpc] callers: {caller:?} is not \"any\", \"spawner\", \"children\" or an actor id"
                );
            }
        }
        Ok(())
    }
}

/// `[inspect]`: a second port, on 127.0.0.1 only, that answers just the ops
/// that report ([`READ_ONLY_OPS`]): for a page that shows the daemon, so it
/// needn't hold the control port, which also evaluates, stops and shuts down.
/// `[podman]`, empty: actors may run containers. No section: podman's verbs
/// refuse, since a container can mount any path the daemon's user reads (0156).
#[derive(Debug, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct PodmanConfig {}

/// No section: no such port.
#[derive(Debug, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct InspectConfig {
    port: u16,
}

/// What the `[inspect]` port answers. `inspect ID` asks the session for its
/// `(memory-stats)`, which changes nothing.
const READ_ONLY_OPS: &[&str] = &["inspect", "chain-tail", "status", "list"];

/// `[tcp.server_tls]`: the certificate and key (PEM) for `(tcp-tls-server conn)`.
/// Read once, when the daemon starts. A file that can't be read logs an error and
/// the verb reports TLS as not configured; the daemon still starts.
/// `[tcp.client_tls] ca_cert`: a CA file (PEM) that `(tcp-tls-client conn name)`
/// trusts INSTEAD of the web roots, for a daemon that talks only to servers with
/// certificates from its own CA (a test's, field 0268). Only this daemon's own config
/// sets it, a session can't (Theater refuses a child's ca_cert that isn't its
/// spawner's), and there is no switch that skips verification.
#[derive(Debug, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct TcpConfig {
    server_tls: Option<ServerTlsConfig>,
    client_tls: Option<ClientTlsFileConfig>,
}

#[derive(Debug, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct ClientTlsFileConfig {
    ca_cert: PathBuf,
}

#[derive(Debug, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct ServerTlsConfig {
    cert: PathBuf,
    key: PathBuf,
}

fn default_config_path() -> Option<PathBuf> {
    std::env::var_os("HOME").map(|h| PathBuf::from(h).join(".config/theater-repl/config.toml"))
}

fn expand_tilde(path: PathBuf) -> PathBuf {
    match (path.strip_prefix("~"), std::env::var_os("HOME")) {
        (Ok(rest), Some(home)) => PathBuf::from(home).join(rest),
        _ => path,
    }
}

impl ReplConfig {
    /// Read the config's relative paths from `dir`. (A service's `start` stays
    /// relative to the filesystem root.)
    fn paths_from(&mut self, dir: &Path) {
        let tcp = self.tcp.as_mut();
        let (server, client) = tcp.map_or((None, None), |tcp| {
            (tcp.server_tls.as_mut(), tcp.client_tls.as_mut())
        });
        let paths = (self.filesystem.root.iter_mut())
            .chain(self.keys.iter_mut().map(|keys| &mut keys.dir))
            .chain(
                server
                    .into_iter()
                    .flat_map(|tls| [&mut tls.cert, &mut tls.key]),
            )
            .chain(client.into_iter().map(|tls| &mut tls.ca_cert))
            .chain(
                (self.services.iter_mut())
                    .flat_map(|s| s.manifest.iter_mut().chain(s.roster.iter_mut())),
            );
        for path in paths {
            // through components, so that "." is `dir` itself
            *path = dir.join(&*path).components().collect();
        }
    }

    /// The user's config, read from `path`, for the daemon of a project with no file: `dir`.
    /// Every such folder's daemon uses it, so what describes one daemon is left out: the
    /// filesystem (which is the folder), the services and the inspect port.
    fn for_folder(mut self, dir: PathBuf, path: Option<&Path>) -> Self {
        if let Some(home) = path.and_then(Path::parent) {
            self.paths_from(home);
        }
        let filesystem = std::mem::take(&mut self.filesystem);
        let left_out: Vec<&str> = [
            (
                "[filesystem]",
                filesystem.root.is_some() || !filesystem.read || !filesystem.write,
            ),
            (
                "[[service]]",
                !std::mem::take(&mut self.services).is_empty(),
            ),
            ("[inspect]", self.inspect.take().is_some()),
        ]
        .into_iter()
        .filter_map(|(section, there)| there.then_some(section))
        .collect();
        if let Some(path) = path
            && !left_out.is_empty()
        {
            self.note = Some(format!(
                "theater-repl: not using {} from {}: that is for a daemon named by its port \
                 (theater-repl -p PORT serve), and this one is the folder's",
                left_out.join(", "),
                path.display()
            ));
        }
        self.filesystem.root = Some(dir);
        if self.keys.is_none() {
            self.keys = default_keys_dir().map(|dir| KeysConfig { dir });
        }
        self
    }
}

/// `$XDG_DATA_HOME/theater-repl/keys`, by default under ~/.local/share: where a project
/// with no file keeps keys, if the user's config doesn't say.
fn default_keys_dir() -> Option<PathBuf> {
    let data = match std::env::var_os("XDG_DATA_HOME").filter(|dir| !dir.is_empty()) {
        Some(dir) => PathBuf::from(dir),
        None => PathBuf::from(std::env::var_os("HOME")?).join(".local/share"),
    };
    Some(data.join("theater-repl/keys"))
}

/// Resolve config: an explicit `--config`, else the project's file, else the user's
/// (the default path, if it exists), which a project with no file adapts
/// ([`ReplConfig::for_folder`]), else the default. An explicit path that is missing is an
/// error; a missing default path is not.
fn load_config(explicit: &Option<PathBuf>, project: Option<Project>) -> Result<ReplConfig> {
    let (path, config) = match (explicit, project) {
        (
            None,
            Some(Project {
                file: Some(file), ..
            }),
        ) => file,
        (explicit, project) => {
            // `--config` is the whole config, wherever it is used.
            let folder = project.filter(|_| explicit.is_none()).map(|p| p.dir);
            let path = match explicit {
                Some(p) => Some(p.clone()),
                None => default_config_path().filter(|p| p.exists()),
            };
            let Some(path) = path else {
                let config = ReplConfig::default();
                return Ok(match folder {
                    Some(dir) => config.for_folder(dir, None),
                    None => config,
                });
            };
            let config = parse_config(&path)?;
            anyhow::ensure!(
                config.port.is_none() && config.session.is_none(),
                "in config {}: port and session belong in a project's {}",
                path.display(),
                project::FILE
            );
            let config = match folder {
                Some(dir) => config.for_folder(dir, Some(&path)),
                None => config,
            };
            (path, config)
        }
    };
    boot::validate(&config.services, config.filesystem.root.as_deref())
        .with_context(|| format!("in config {}", path.display()))?;
    boot::note_config(&path);
    Ok(config)
}

fn parse_config(path: &Path) -> Result<ReplConfig> {
    let text = std::fs::read_to_string(path)
        .with_context(|| format!("reading config {}", path.display()))?;
    let mut config: ReplConfig =
        toml::from_str(&text).with_context(|| format!("parsing config {}", path.display()))?;
    config.filesystem.root = config.filesystem.root.map(expand_tilde);
    if let Some(keys) = &mut config.keys {
        keys.dir = expand_tilde(std::mem::take(&mut keys.dir));
    }
    if let Some(rpc) = &config.rpc {
        rpc.validate()
            .with_context(|| format!("in config {}", path.display()))?;
    }
    Ok(config)
}

fn fs_access(config: &ReplConfig) -> Result<wisp_interpreter_actor::FsAccess> {
    if let Some(root) = &config.filesystem.root {
        // Create the configured library root up front so first use is smooth.
        std::fs::create_dir_all(root)
            .with_context(|| format!("creating filesystem root {}", root.display()))?;
        eprintln!("filesystem root: {}", root.display());
    }
    Ok(wisp_interpreter_actor::FsAccess {
        root: config.filesystem.root.clone(),
        read: config.filesystem.read,
        write: config.filesystem.write,
    })
}

async fn new_runtime(loaded: &Loaded, config: &ReplConfig) -> Result<Runtime> {
    // The standard library is in every bundle; a bundle's own entry for the same
    // path wins.
    let mut sources: BTreeMap<String, String> = STD_SOURCES
        .iter()
        .map(|(path, text)| (path.to_string(), text.to_string()))
        .collect();
    let bundled: BTreeMap<String, String> = serde_json::from_str(&loaded.bundle_json)?;
    sources.extend(bundled);
    let http = match &config.http {
        Some(http) => wisp_interpreter_actor::HttpAccess {
            allowed_hosts: http.allowed_hosts.clone(),
        },
        None => Default::default(),
    };
    let grants = wisp_interpreter_actor::Grants {
        fs: fs_access(config)?,
        http,
        keys: theater_handler_keys::KeysHandlerConfig {
            dir: config.keys.as_ref().map(|keys| keys.dir.clone()),
        },
        tcp: theater_handler_tcp::TcpHandlerConfig {
            server_tls: config
                .tcp
                .as_ref()
                .and_then(|tcp| tcp.server_tls.as_ref())
                .map(|tls| theater_handler_tcp::ServerTlsConfig {
                    enabled: true,
                    cert: tls.cert.clone(),
                    key: tls.key.clone(),
                    // Plain on accept; STARTTLS upgrades a connection when asked.
                    auto_handshake: false,
                }),
            // (tcp-tls-client conn name) upgrades an outbound connection, checking
            // the server's certificate against the web roots and `name`. Plain on
            // connect, so nothing changes for a session that never asks.
            client_tls: Some(theater_handler_tcp::ClientTlsConfig {
                enabled: true,
                ca_cert: config
                    .tcp
                    .as_ref()
                    .and_then(|tcp| tcp.client_tls.as_ref())
                    .map(|c| c.ca_cert.clone()),
                skip_verify: false,
                // a pin (theater#275) is a per-actor choice, in its manifest's
                // client_tls; the daemon's own default trusts the roots or ca_cert
                pin_sha256: None,
                auto_handshake: false,
            }),
            ..Default::default()
        },
        rpc: theater_handler_rpc::RpcHandlerConfig {
            callers: config.rpc.as_ref().map(|rpc| rpc.callers.clone()),
        },
        podman: config.podman.is_some(),
        // a child spawned with package = "built-in" runs this daemon's interpreter
        built_in: Some(Arc::new(EMBEDDED_WASM.to_vec())),
    };
    Runtime::new(SourceBundle::new(sources)?, grants).await
}

// ---- the daemon -----------------------------------------------------------

/// Everything a connection can touch. The session registry is `runtime.sessions`
/// (shared with the actors, for `(sessions)`). `default` is what `new` starts
/// sessions from; `startup` is the actor the daemon was launched with, for
/// `set-default --reset`. `services` is the boot list and its supervisor's state.
struct Daemon {
    runtime: Runtime,
    default: Mutex<ActorSource>,
    startup: ActorSource,
    services: boot::Services,
    /// The folder of the project whose daemon this is.
    project: Option<String>,
    /// Held while `new` looks for a name and takes it, so two at once can't both.
    naming: Mutex<()>,
    port: u16,
    shutdown: tokio::sync::Notify,
    started: Instant,
}

async fn serve(
    loaded: Loaded,
    config: ReplConfig,
    port: u16,
    // the project's name, and its marker
    project: Option<(String, PathBuf)>,
    owner: &mut Option<Owner>,
) -> Result<()> {
    // said at start, so a daemon that trusts only its own CA is plain to see (lux, field 0268)
    if let Some(ca) = config.tcp.as_ref().and_then(|t| t.client_tls.as_ref()) {
        eprintln!(
            "theater-repl: client TLS trusts only the CA in {} (not the web roots)",
            ca.ca_cert.display()
        );
    }
    let (project, marker) = project.unzip();
    let runtime = new_runtime(&loaded, &config).await?;
    let address = std::net::SocketAddr::from(([127, 0, 0, 1], port));
    let taken = |error: &std::io::Error| error.kind() == std::io::ErrorKind::AddrInUse;
    let listener = match tokio::net::TcpListener::bind(address).await {
        // Another owner's daemon, or a terminal's, has the project's port. This owner
        // learns the port from `listening` below.
        Err(error) if taken(&error) && owner.is_some() && project.is_some() => {
            tokio::net::TcpListener::bind(("127.0.0.1", 0)).await
        }
        bound => bound,
    }
    .with_context(|| format!("binding {address} (is a daemon already on this port?)"))?;
    let address = listener.local_addr()?;
    let port = address.port();
    let log = match &owner {
        Some(owner) => {
            let log = owner::log_path(port)?;
            owner.log_to(&log)?;
            Some(log)
        }
        None => None,
    };
    if let Some(note) = &config.note {
        eprintln!("{note}");
    }
    let reports = match &config.inspect {
        Some(inspect) => {
            let address = std::net::SocketAddr::from(([127, 0, 0, 1], inspect.port));
            match tokio::net::TcpListener::bind(address).await {
                Ok(listener) => {
                    eprintln!("theater-repl inspect port (read-only) on {address}");
                    Some(listener)
                }
                // The file names one port, and each of its owners has a daemon.
                Err(error) if taken(&error) && owner.is_some() => {
                    eprintln!("theater-repl: no inspect port, as {address} is taken");
                    None
                }
                Err(error) => {
                    return Err(error)
                        .with_context(|| format!("binding the [inspect] port {address}"));
                }
            }
        }
        None => None,
    };
    let daemon = Arc::new(Daemon {
        runtime,
        default: Mutex::new(loaded.actor.clone()),
        startup: loaded.actor,
        services: boot::Services::new(config.services, config.filesystem.root),
        project,
        naming: Mutex::new(()),
        port,
        shutdown: tokio::sync::Notify::new(),
        started: Instant::now(),
    });
    boot::boot(&daemon);
    eprintln!("theater-repl daemon on {address}");
    match &daemon.project {
        Some(dir) => eprintln!("evaluate, in {dir}:  theater-repl eval '(+ 1 2)'"),
        None => eprintln!("create a session:  theater-repl new -p {port}"),
    }

    if let (Some(owner), Some(log)) = (&mut *owner, &log) {
        owner.listening(port, log);
    }

    // Triggered by the `shutdown` op (the `theater-repl down` client command), so
    // the daemon can be brought down cleanly over the socket — no pid-hunting.
    let mut connections = tokio::task::JoinSet::new();
    let (mut control, mut inspect) = (AcceptBackoff::default(), AcceptBackoff::default());
    let stop = tokio::signal::ctrl_c();
    let gone = project::gone(marker.as_deref());
    let owner_gone = async {
        match &*owner {
            Some(owner) => owner.gone().await,
            None => std::future::pending().await,
        }
    };
    tokio::pin!(stop, gone, owner_gone);
    loop {
        tokio::select! {
            _ = &mut stop => break,
            _ = &mut owner_gone => {
                eprintln!("theater-repl daemon going down: the program that started it ended");
                break;
            }
            _ = &mut gone => {
                eprintln!(
                    "theater-repl daemon going down: its project {} is gone",
                    marker.as_deref().unwrap_or(Path::new("")).display()
                );
                break;
            }
            _ = daemon.shutdown.notified() => {
                eprintln!("theater-repl daemon going down");
                break;
            }
            accepted = listener.accept() => match accepted {
                Ok((stream, _)) => {
                    control.accepted("control");
                    let daemon = daemon.clone();
                    connections.spawn(async move {
                        if let Err(error) = handle(stream, &daemon, false).await {
                            eprintln!("connection error: {error}");
                        }
                    });
                }
                Err(error) => control.failed("control", &error).await,
            },
            accepted = accept_on(&reports) => match accepted {
                Ok((stream, _)) => {
                    inspect.accepted("inspect");
                    let daemon = daemon.clone();
                    connections.spawn(async move {
                        if let Err(error) = handle(stream, &daemon, true).await {
                            eprintln!("connection error: {error}");
                        }
                    });
                }
                Err(error) => inspect.failed("inspect", &error).await,
            },
            Some(_) = connections.join_next(), if !connections.is_empty() => {}
        }
    }
    owner::exit_in_time();
    daemon.services.close();
    let _ = daemon
        .runtime
        .commands
        .send(TheaterCommand::ShutdownRuntime);
    Ok(())
}

/// A failed accept on one of the daemon's own ports (0289). Out of file
/// descriptors (EMFILE/ENFILE), every accept fails at once; the daemon used to
/// return the error from `serve` and exit, ending every session. Now it waits,
/// 10 ms doubling to 1 s, and logs an episode's first error and, when an accept
/// works again, its count, as theater's tcp accept loop does (theater#274). A
/// failure that belongs to one connection (aborted, reset, interrupted) is
/// skipped at once.
#[derive(Default)]
struct AcceptBackoff {
    delay: Option<std::time::Duration>,
    errors: u64,
    since: Option<Instant>,
}

impl AcceptBackoff {
    async fn failed(&mut self, port: &str, error: &std::io::Error) {
        use std::io::ErrorKind::{ConnectionAborted, ConnectionReset, Interrupted};
        if matches!(
            error.kind(),
            ConnectionAborted | ConnectionReset | Interrupted
        ) {
            return;
        }
        self.errors += 1;
        if self.since.is_none() {
            self.since = Some(Instant::now());
            eprintln!(
                "theater-repl: accept on the {port} port failed: {error}; backing off until it works"
            );
        }
        let delay = self
            .delay
            .map_or(std::time::Duration::from_millis(10), |d| {
                (d * 2).min(std::time::Duration::from_secs(1))
            });
        self.delay = Some(delay);
        tokio::time::sleep(delay).await;
    }

    fn accepted(&mut self, port: &str) {
        if let Some(since) = self.since {
            eprintln!(
                "theater-repl: accept on the {port} port works again after {} errors in {:?}",
                self.errors,
                since.elapsed()
            );
        }
        *self = Self::default();
    }
}

/// The next connection on `listener`, or never when there is none.
async fn accept_on(
    listener: &Option<tokio::net::TcpListener>,
) -> std::io::Result<(tokio::net::TcpStream, std::net::SocketAddr)> {
    match listener {
        Some(listener) => listener.accept().await,
        None => std::future::pending().await,
    }
}

/// One request and its answer. `read_only`: the `[inspect]` port, which
/// refuses every op but [`READ_ONLY_OPS`].
async fn handle(
    stream: tokio::net::TcpStream,
    daemon: &Arc<Daemon>,
    read_only: bool,
) -> Result<()> {
    let mut reader = BufReader::new(stream);
    let Some(line) = transport::read_line(&mut reader).await? else {
        return Ok(());
    };
    let request: Value = serde_json::from_str(&line).unwrap_or_else(|_| json!({}));
    let op = request.get("op").and_then(Value::as_str).unwrap_or("");
    let mut data = None;
    let (ok, text) = if read_only && !READ_ONLY_OPS.contains(&op) {
        (
            false,
            format!("error: this port only answers {}", READ_ONLY_OPS.join(", ")),
        )
    } else if op == "wait" {
        // A parked wait ends when its client goes away (0323): the client sends
        // nothing after its one request, so a read that returns is the close.
        // Dropping the wait drops its parked count; nothing was acknowledged
        // that wasn't printed, so a later wait gets the same firings.
        let mut probe = [0u8; 1];
        tokio::select! {
            answer = dispatch(&request, daemon) => answer,
            _ = reader.read(&mut probe) => return Ok(()),
        }
    } else if request.get("data").and_then(Value::as_bool) == Some(true) {
        let (ok, text, found) = dispatch_data(&request, daemon).await;
        data = found;
        (ok, text)
    } else {
        dispatch(&request, daemon).await
    };
    let mut stream = reader.into_inner();
    let mut response = json!({ "ok": ok, "text": text });
    if let Some(data) = data {
        response["data"] = data;
    }
    stream.write_all(response.to_string().as_bytes()).await?;
    stream.write_all(b"\n").await?;
    Ok(())
}

fn field<'a>(request: &'a Value, key: &str) -> &'a str {
    request.get(key).and_then(Value::as_str).unwrap_or("")
}

/// The actor a request names with `manifest`, or the daemon's current default.
async fn requested_actor(request: &Value, daemon: &Daemon) -> Result<ActorSource> {
    match request.get("manifest").and_then(Value::as_str) {
        Some(path) => ActorSource::from_manifest(Path::new(path)),
        None => Ok(daemon.default.lock().await.clone()),
    }
}

/// Start an actor, check that it answers `evaluate`, then stop it. `set-default`
/// runs this so a broken build can't become everyone's next session.
async fn probe(runtime: &Runtime, actor: &ActorSource) -> Result<()> {
    let session = runtime
        .spawn_with_manifest((*actor.wasm).clone(), actor.manifest.clone())
        .await?;
    let answer = session.evaluate("(+ 1 2)").await;
    let _ = session.stop().await;
    match answer? {
        output if output == "3" => Ok(()),
        output => anyhow::bail!("(+ 1 2) gave {output:?}, expected 3"),
    }
}

/// [`dispatch`] for a client that is a program: the text, and for the ops that have it the
/// result as data. A failure that isn't the code's own (no such session) has only text.
async fn dispatch_data(request: &Value, daemon: &Arc<Daemon>) -> (bool, String, Option<Value>) {
    let (ok, text) = match field(request, "op") {
        "eval" => {
            let session = match daemon.runtime.find(field(request, "id")).await {
                Ok(session) => session,
                Err(error) => return (false, error.to_string(), None),
            };
            match session.evaluate_data(field(request, "form")).await {
                Ok(found) => {
                    let data = evaluation_data(&found);
                    return (!found.failed, found.text, Some(data));
                }
                Err(error) => (false, format!("error: {error}")),
            }
        }
        "list" => {
            let (ok, text) = dispatch(request, daemon).await;
            match daemon.runtime.sessions.list().await {
                Ok(sessions) if ok => {
                    let data = sessions
                        .iter()
                        .map(|session| {
                            let note = daemon.runtime.sessions.noted(&session.id);
                            json!({
                                "id": short_id(&sessions, &session.id),
                                "name": session.name,
                                "actor": session.id.to_string(),
                                "age_seconds": note.as_ref().map(|n| n.since.elapsed().as_secs()),
                                "source": note.as_ref().map(|n| &n.source),
                            })
                        })
                        .collect();
                    return (true, text, Some(Value::Array(data)));
                }
                _ => (ok, text),
            }
        }
        _ => dispatch(request, daemon).await,
    };
    (ok, text, None)
}

/// {"value","type"}, a string's value being its text, or {"error": {"message", ...}} with
/// what is known of its place.
fn evaluation_data(found: &Evaluation) -> Value {
    if found.failed {
        let mut error = json!(found.place);
        let message = found.text.strip_prefix("error:").unwrap_or(&found.text);
        error["message"] = json!(message.trim_start());
        return json!({ "error": error });
    }
    let value = match found.ty.as_deref() {
        Some("string") => unquote(&found.text),
        _ => None,
    };
    json!({ "value": value.as_ref().unwrap_or(&found.text), "type": found.ty })
}

async fn dispatch(request: &Value, daemon: &Arc<Daemon>) -> (bool, String) {
    match field(request, "op") {
        // `theater-repl down`: reply first, then wake the serve loop to exit.
        "shutdown" => {
            daemon.shutdown.notify_one();
            (true, "daemon going down".to_string())
        }
        // Which project's daemon is this? A client that wasn't given a port asks first.
        "project" => (true, daemon.project.clone().unwrap_or_default()),
        "new" => match new_session(request, daemon).await {
            Ok((id, _)) => (true, id),
            Err(error) => (false, format!("error: {error:#}")),
        },
        // The session of this name, made if it's missing: "ID made" or "ID running".
        "session" => match new_session(request, daemon).await {
            Ok((id, true)) => (true, format!("{id} made")),
            Ok((id, false)) => (true, format!("{id} running")),
            Err(error) => (false, format!("error: {error:#}")),
        },
        "set-default" => {
            let actor = if request.get("reset").and_then(Value::as_bool) == Some(true) {
                daemon.startup.clone()
            } else if request.get("manifest").and_then(Value::as_str).is_some() {
                match requested_actor(request, daemon).await {
                    Ok(actor) => actor,
                    Err(error) => {
                        return (false, format!("error: could not load actor: {error:#}"));
                    }
                }
            } else {
                return (false, "error: set-default needs a manifest or reset".into());
            };
            if let Err(error) = probe(&daemon.runtime, &actor).await {
                return (
                    false,
                    format!("error: actor failed its check, default unchanged: {error:#}"),
                );
            }
            let origin = actor.origin.clone();
            *daemon.default.lock().await = actor;
            (true, format!("new sessions now start from {origin}"))
        }
        "eval" => run(daemon, field(request, "id"), field(request, "form")).await,
        // A read names a cursor or a seq. Clients that predate cursors name
        // neither and get the old poll-events read (and those that predate "text"
        // get the full list of firings).
        "read" => match reader_form(request) {
            Some(form) => run(daemon, field(request, "id"), &form).await,
            None => {
                let form = if request.get("text").and_then(Value::as_bool) == Some(true) {
                    "(poll-events \"text\")"
                } else {
                    "(poll-events)"
                };
                run(daemon, field(request, "id"), form).await
            }
        },
        "ack" => match ack_form(request) {
            Some(form) => run(daemon, field(request, "id"), &form).await,
            None => (false, "error: ack needs a cursor and a seq".into()),
        },
        "wait" => wait(daemon, request).await,
        "cursors" => cursors(daemon, field(request, "id")).await,
        "list" => {
            let interpreters = match daemon.runtime.sessions.list().await {
                Ok(interpreters) => interpreters,
                Err(error) => return (false, format!("error: {error:#}")),
            };
            if interpreters.is_empty() {
                return (
                    true,
                    "no sessions — create one with: theater-repl new".into(),
                );
            }
            // SOURCE stays last: lib/sessions.wisp reads ACTOR as the 4th word.
            let mut out = format!(
                "{:<9} {:<16} {:>5}  {:<36}  {}",
                "ID", "NAME", "AGE", "ACTOR", "SOURCE"
            );
            for interpreter in &interpreters {
                let (age, source) = shown(daemon.runtime.sessions.noted(&interpreter.id).as_ref());
                out.push_str(&format!(
                    "\n{:<9} {:<16} {:>5}  {:<36}  {}",
                    short_id(&interpreters, &interpreter.id),
                    interpreter.name,
                    age,
                    interpreter.id,
                    source
                ));
            }
            (true, out)
        }
        "status" => match request.get("id").and_then(Value::as_str) {
            Some(target) => {
                let interpreters = match daemon.runtime.interpreters().await {
                    Ok(interpreters) => interpreters,
                    Err(error) => return (false, format!("error: {error:#}")),
                };
                match resolve(&interpreters, target) {
                    Ok(interpreter) => {
                        let (age, source) =
                            shown(daemon.runtime.sessions.noted(&interpreter.id).as_ref());
                        (
                            true,
                            format!(
                                "session {}\n  name:   {}\n  actor:  {}\n  source: {source}\n  age:    {age}",
                                short_id(&interpreters, &interpreter.id),
                                interpreter.name,
                                interpreter.id,
                            ),
                        )
                    }
                    Err(error) => (false, error.to_string()),
                }
            }
            None => match daemon.runtime.interpreters().await {
                Ok(interpreters) => {
                    let mut out = format!(
                        "daemon up — {} session(s)\n  default actor: {}",
                        interpreters.len(),
                        daemon.default.lock().await.origin
                    );
                    if let Some(project) = &daemon.project {
                        out.push_str(&format!("\n  project: {project} (port {})", daemon.port));
                    }
                    if !daemon.services.is_empty() {
                        out.push_str("\nservices:");
                        for line in daemon.services.render(&interpreters).lines() {
                            out.push_str(&format!("\n  {line}"));
                        }
                    }
                    (true, out)
                }
                Err(error) => (false, format!("error: {error:#}")),
            },
        },
        "inspect" => {
            let answer = match request.get("id").and_then(Value::as_str) {
                Some(target) => inspect::session(daemon, target).await,
                None => inspect::all(daemon).await,
            };
            match answer {
                Ok(text) => (true, text),
                Err(error) => (false, error),
            }
        }
        "chain-tail" => {
            let n = request.get("n").and_then(Value::as_u64).unwrap_or(20) as usize;
            let kind = request.get("kind").and_then(Value::as_str);
            match inspect::chain_tail(daemon, field(request, "id"), n, kind).await {
                Ok(text) => (true, text),
                Err(error) => (false, error),
            }
        }
        "services" => match daemon.runtime.interpreters().await {
            Ok(interpreters) => (true, daemon.services.render(&interpreters)),
            Err(error) => (false, format!("error: {error:#}")),
        },
        "start" => match boot::start(daemon, field(request, "name")) {
            Ok(text) => (true, text),
            Err(error) => (false, format!("error: {error:#}")),
        },
        "stop" => {
            let target = field(request, "id");
            match daemon.runtime.find(target).await {
                Ok(session) => {
                    // A service stopped on purpose is not restarted.
                    daemon.services.stopping(session.id);
                    match session.stop().await {
                        Ok(()) => (true, format!("stopped {target}")),
                        Err(error) => (false, format!("error: could not stop {target}: {error:#}")),
                    }
                }
                Err(_) if daemon.services.stop_named(target) => {
                    (true, format!("stopped service {target}"))
                }
                Err(error) => (false, error.to_string()),
            }
        }
        other => (false, format!("unknown op: {other}")),
    }
}

/// `new`: spawn an interpreter actor under the requested name, and print its id.
/// The runtime holds the name, so it is the address from now on; a name another
/// interpreter already has is refused rather than made ambiguous, or, with `reuse`,
/// is the answer. Also says whether the session was made.
async fn new_session(request: &Value, daemon: &Daemon) -> Result<(String, bool)> {
    let reuse = request.get("reuse").and_then(Value::as_bool) == Some(true);
    if let (true, Some(name)) = (reuse, request.get("name").and_then(Value::as_str)) {
        daemon.services.settled(name).await?;
    }
    let _naming = daemon.naming.lock().await;
    let actor = requested_actor(request, daemon)
        .await
        .context("could not load actor")?;
    let name = match request.get("name").and_then(Value::as_str) {
        Some(name) => {
            let interpreters = daemon.runtime.interpreters().await?;
            if let Some(taken) = interpreters.iter().find(|i| i.name == name) {
                if reuse {
                    // An error if several have the name.
                    let id = resolve(&interpreters, name)?.id;
                    let (_, source) = shown(daemon.runtime.sessions.noted(&id).as_ref());
                    anyhow::ensure!(
                        request.get("manifest").and_then(Value::as_str).is_none()
                            || source == actor.origin,
                        "the session {name} already runs another actor ({source}); \
                         stop it first: theater-repl stop {name}"
                    );
                    return Ok((short_id(&interpreters, &id), false));
                }
                anyhow::bail!("a session named {name} already exists: {}", taken.id);
            }
            name.to_string()
        }
        None => actor.manifest.name.clone(),
    };
    let session = daemon
        .runtime
        .spawn_named((*actor.wasm).clone(), actor.manifest.clone(), name)
        .await
        .context("could not create session")?;
    daemon.runtime.sessions.note(
        session.id,
        Note {
            source: actor.origin,
            since: Instant::now(),
            start: None,
        },
    );
    let interpreters = daemon.runtime.interpreters().await?;
    Ok((short_id(&interpreters, &session.id), true))
}

/// A note's age and source as `list`/`status` show them; "-" when there is none.
fn shown(note: Option<&Note>) -> (String, String) {
    match note {
        Some(note) => (
            format!("{}s", note.since.elapsed().as_secs()),
            note.source.clone(),
        ),
        None => ("-".into(), "-".into()),
    }
}

/// Evaluate `form` in the session `target` names; `ok` is false when the result is
/// a diagnostic.
async fn run(daemon: &Daemon, target: &str, form: &str) -> (bool, String) {
    match daemon.runtime.find(target).await {
        Ok(session) => match session.evaluate(form).await {
            Ok(output) => (!output.starts_with("error:"), output),
            Err(error) => (false, format!("error: {error}")),
        },
        Err(error) => (false, error.to_string()),
    }
}

// ---- event readers (daemon side) -----------------------------------------
//
// The session numbers its trigger firings and never removes one when it is read
// (wisp docs/proposals/SESSION-INBOX.md). A reader asks for the firings after a
// cursor or a seq, and the client acknowledges a cursor only after it printed.

/// A Wisp string literal for `s`.
fn wisp_string(s: &str) -> String {
    format!("\"{}\"", s.replace('\\', "\\\\").replace('"', "\\\""))
}

/// The form that reads what a `read`/`wait` request names: a cursor, or the seq
/// in `after`. "text" requests get the daemon's "wire" text (a `next lost` line
/// first). None when the request names neither (an old client).
fn reader_form(request: &Value) -> Option<String> {
    let max = request
        .get("max")
        .and_then(Value::as_u64)
        .map(|max| format!(" {max}"))
        .unwrap_or_default();
    let mode = if request.get("text").and_then(Value::as_bool) == Some(true) {
        " \"wire\""
    } else {
        ""
    };
    if let Some(cursor) = request.get("cursor").and_then(Value::as_str) {
        Some(format!("(event-read {}{max}{mode})", wisp_string(cursor)))
    } else {
        let after = request.get("after").and_then(Value::as_u64)?;
        Some(format!("(events-after {after}{max}{mode})"))
    }
}

/// `(event-ack CURSOR SEQ)` for an ack request; `"seq": "head"` acknowledges
/// everything recorded so far.
fn ack_form(request: &Value) -> Option<String> {
    let cursor = request.get("cursor").and_then(Value::as_str)?;
    let seq = match request.get("seq")? {
        Value::String(head) if head == "head" => "(event-head)".to_string(),
        seq => seq.as_u64()?.to_string(),
    };
    Some(format!("(event-ack {} {seq})", wisp_string(cursor)))
}

/// A seq as the session prints it: a plain integer, or with an `s64` suffix
/// once it no longer fits an s32.
fn parse_seq(printed: &str) -> Option<u64> {
    printed.trim_end_matches("s64").parse().ok()
}

/// The `(next, lost)` a reader result starts with, and whether it carries
/// anything to show (firings, or a report of lost ones). `text` results are the
/// "wire" string; the others the `(next lost firing...)` list.
fn reader_head(printed: &str, text: bool) -> Option<(u64, u64, bool)> {
    if text {
        let wire = unquote(printed)?;
        let (head, body) = wire.split_once('\n').unwrap_or((&wire, ""));
        let (next, lost) = head.split_once(' ')?;
        let (next, lost) = (parse_seq(next)?, parse_seq(lost)?);
        Some((next, lost, lost > 0 || !body.is_empty()))
    } else {
        let mut parts = printed.strip_prefix('(')?.splitn(3, [' ', ')']);
        let next = parse_seq(parts.next()?)?;
        let lost = parse_seq(parts.next()?)?;
        let rest = parts.next().unwrap_or("").trim();
        Some((next, lost, lost > 0 || !rest.is_empty()))
    }
}

/// Block until the session has firings after the request's cursor (or seq),
/// then answer with them, like `read`. Waiting costs no evaluation: the
/// session reports each new seq through `wisp-events.event-recorded`.
async fn wait(daemon: &Daemon, request: &Value) -> (bool, String) {
    let target = field(request, "id");
    let Some(mut form) = reader_form(request) else {
        return (false, "error: wait needs a cursor or a seq".into());
    };
    let cursor = request.get("cursor").and_then(Value::as_str);
    let mut parked = None;
    let text = request.get("text").and_then(Value::as_bool) == Some(true);
    let session = match daemon.runtime.find(target).await {
        Ok(session) => session,
        Err(error) => return (false, error.to_string()),
    };
    // The previous batch's acknowledgement rides on the next wait (follow).
    if let Some(ack) = request.get("ack").and_then(|_| {
        let mut ack = request.clone();
        ack["seq"] = request["ack"].clone();
        ack_form(&ack)
    }) {
        let (ok, output) = run(daemon, target, &ack).await;
        if !ok {
            return (false, output);
        }
    }
    let deadline = request
        .get("timeout_ms")
        .and_then(Value::as_u64)
        .filter(|ms| *ms > 0)
        .map(|ms| tokio::time::Instant::now() + std::time::Duration::from_millis(ms));
    // Subscribe before the first read, so nothing recorded after it is missed.
    let mut recorded = daemon.runtime.events.subscribe(session.id);
    loop {
        let (ok, output) = match session.evaluate(&form).await {
            Ok(output) => (!output.starts_with("error:"), output),
            Err(error) => (false, format!("error: {error}")),
        };
        if !ok {
            return (false, output);
        }
        match reader_head(&output, text) {
            Some((_, _, true)) => return (true, output),
            // Nothing yet. Read after the seq the cursor was at from now on, not
            // after the cursor: another reader of the same cursor (a second
            // monitor) may acknowledge the next firing before this one re-reads.
            Some((next, _, false)) if parked.is_none() => {
                if let Some(cursor) = cursor {
                    parked = Some(daemon.runtime.events.park(session.id, cursor));
                    let mut after = request.clone();
                    after.as_object_mut().map(|fields| fields.remove("cursor"));
                    after["after"] = json!(next);
                    form = reader_form(&after).expect("a seq names a read");
                }
            }
            Some(_) => {}
            None => return (false, format!("error: unexpected reader output: {output}")),
        }
        // Sleep until a firing is recorded, the deadline passes, or the session
        // stops (checked every few seconds; a stopped session records nothing).
        loop {
            let timeout = async {
                match deadline {
                    Some(deadline) => tokio::time::sleep_until(deadline).await,
                    None => std::future::pending().await,
                }
            };
            tokio::select! {
                changed = recorded.changed() => {
                    if changed.is_err() {
                        recorded = daemon.runtime.events.subscribe(session.id);
                    }
                    // A burst of firings comes back as one batch.
                    tokio::time::sleep(std::time::Duration::from_millis(100)).await;
                    break;
                }
                _ = timeout => return (true, output),
                _ = tokio::time::sleep(std::time::Duration::from_secs(5)) => {
                    if daemon.runtime.dead.contains(&session.id)
                        || daemon.runtime.attach(session.id).await.is_err()
                    {
                        daemon.runtime.events.forget(&session.id);
                        return (false, format!("error: session {target} stopped"));
                    }
                }
            }
        }
    }
}

/// `NAME SEQ BEHIND WAITING` for each of a session's cursors.
async fn cursors(daemon: &Daemon, target: &str) -> (bool, String) {
    let (ok, head) = run(daemon, target, "(event-head)").await;
    if !ok {
        return (false, head);
    }
    let (ok, list) = run(daemon, target, "(event-cursors)").await;
    if !ok {
        return (false, list);
    }
    let head = parse_seq(&head).unwrap_or(0);
    let parked = match daemon.runtime.find(target).await {
        Ok(session) => daemon.runtime.events.parked(session.id),
        Err(_) => Vec::new(),
    };
    let waiting = |name: &str| {
        parked
            .iter()
            .find(|(cursor, _)| cursor == name)
            .map_or(0, |(_, count)| *count)
    };
    let mut out = format!(
        "{:<16} {:>8} {:>8} {:>8}",
        "NAME", "SEQ", "BEHIND", "WAITING"
    );
    // (("name" seq) ...): names are written as Wisp strings.
    for entry in list.split("(\"").skip(1) {
        let Some((name, rest)) = entry.split_once("\" ") else {
            continue;
        };
        let seq = parse_seq(rest.split(')').next().unwrap_or("")).unwrap_or(0);
        let name = name.replace("\\\"", "\"").replace("\\\\", "\\");
        out.push_str(&format!(
            "\n{:<16} {:>8} {:>8} {:>8}",
            name,
            seq,
            head.saturating_sub(seq),
            waiting(&name)
        ));
    }
    if out.lines().count() == 1 {
        out.push_str(&format!("\n(no cursors; head is {head})"));
    }
    (true, out)
}

// ---- the client -----------------------------------------------------------

/// The session a command means: the one it names, else the project's, unless a port was
/// given outright. The project's session is made if it isn't there.
async fn session(port: u16, project: &Option<Project>, id: Option<String>) -> Result<String> {
    let name = match (id, project) {
        (None, Some(project)) => project.session.clone(),
        (Some(id), Some(project)) if id == project.session => id,
        (Some(id), _) => return Ok(id),
        (None, None) => {
            use clap::{CommandFactory, error::ErrorKind};
            Args::command()
                .error(
                    ErrorKind::MissingRequiredArgument,
                    "which session? Name one: with the daemon's port given (-p or \
                     $THEATER_REPL_PORT) there is no default",
                )
                .exit()
        }
    };
    let request = json!({ "op": "session", "name": name, "reuse": true });
    let (ok, answer) = transport::request(port, request).await?;
    match answer.split_once(' ') {
        Some((id, "running")) if ok => Ok(id.to_string()),
        Some((id, "made")) if ok => {
            // Said, because definitions made in an earlier one are gone.
            eprintln!("theater-repl: new session {name} ({id})");
            Ok(id.to_string())
        }
        _ => anyhow::bail!("{answer}"),
    }
}

async fn run_client(command: Command, port: u16, project: Option<Project>) -> Result<()> {
    match command {
        Command::New { name, manifest } => {
            let manifest = manifest
                .map(|path| absolute("manifest", &path))
                .transpose()?;
            send(
                port,
                json!({ "op": "new", "name": name, "manifest": manifest, "reuse": project.is_some() }),
            )
            .await
        }
        Command::SetDefault { manifest, reset } => {
            let manifest = manifest
                .map(|path| absolute("manifest", &path))
                .transpose()?;
            send(
                port,
                json!({ "op": "set-default", "manifest": manifest, "reset": reset }),
            )
            .await
        }
        Command::List => send(port, json!({ "op": "list" })).await,
        Command::Project => {
            let here = json!({
                "dir": project.as_ref().map(Project::name),
                "port": port,
                "session": project.as_ref().map(|p| &p.session),
            });
            println!("{here}");
            Ok(())
        }
        Command::Eval { id, form, literal } => {
            let (id, form) = match (id, form) {
                (Some(form), None) if project.is_some() && project::is_form(&form) => {
                    (None, Some(form))
                }
                given => given,
            };
            let id = session(port, &project, id).await?;
            let form = read_form(form).await?;
            let request = json!({ "op": "eval", "id": id, "form": form });
            if literal {
                send(port, request).await
            } else {
                send_raw(port, request).await
            }
        }
        Command::Read { id, from } => read(port, session(port, &project, id).await?, from).await,
        Command::Status { id } => send(port, json!({ "op": "status", "id": id })).await,
        Command::Inspect { id } => send(port, json!({ "op": "inspect", "id": id })).await,
        Command::ChainTail { id, n, kind } => {
            let id = session(port, &project, id).await?;
            send(
                port,
                json!({ "op": "chain-tail", "id": id, "n": n, "kind": kind }),
            )
            .await
        }
        Command::Stop { id } => send(port, json!({ "op": "stop", "id": id })).await,
        Command::Services => send(port, json!({ "op": "services" })).await,
        Command::Start { name } => send(port, json!({ "op": "start", "name": name })).await,
        Command::Down => send(port, json!({ "op": "shutdown" })).await,
        Command::Follow { id, from, from_now } => {
            follow(port, session(port, &project, id).await?, from, from_now).await
        }
        Command::Wait { id, from, timeout } => {
            wait_once(port, session(port, &project, id).await?, from, timeout).await
        }
        Command::Cursors { id } => {
            let id = session(port, &project, id).await?;
            send(port, json!({ "op": "cursors", "id": id })).await
        }
        Command::Serve { .. }
        | Command::Repl
        | Command::Version
        | Command::Check { .. }
        | Command::Upgrade
        | Command::Bundle { .. } => {
            unreachable!("handled in main")
        }
    }
}

/// The daemon has its own working directory, so send it an absolute path. A
/// missing file fails here, before anything reaches the daemon.
fn absolute(what: &str, path: &Path) -> Result<String> {
    let path = std::fs::canonicalize(path)
        .with_context(|| format!("no such {what}: {}", path.display()))?;
    Ok(path.display().to_string())
}

/// Send one request and print the response (stdout on ok, stderr + exit 1 otherwise).
async fn send(port: u16, request: Value) -> Result<()> {
    let (ok, text) = transport::request(port, request).await?;
    if ok {
        if !text.is_empty() {
            println!("{text}");
        }
        Ok(())
    } else {
        eprintln!("{text}");
        std::process::exit(1);
    }
}

/// Like `send`, but a string result prints raw: its text, ending in exactly one
/// newline. An empty string prints nothing; other values print as `send` does.
async fn send_raw(port: u16, request: Value) -> Result<()> {
    let (ok, text) = transport::request(port, request).await?;
    if ok {
        print!("{}", raw_output(&text));
        Ok(())
    } else {
        eprintln!("{text}");
        std::process::exit(1);
    }
}

/// What `send_raw` prints for a printed value.
fn raw_output(printed: &str) -> String {
    let text = unquote(printed).unwrap_or_else(|| printed.to_string());
    if text.is_empty() || text.ends_with('\n') {
        text
    } else {
        text + "\n"
    }
}

/// The contents of a Wisp string literal as the printer writes it (escapes
/// \" \\ \n \t \r), or None when `printed` is not a string literal.
fn unquote(printed: &str) -> Option<String> {
    let body = printed.strip_prefix('"')?.strip_suffix('"')?;
    let mut out = String::with_capacity(body.len());
    let mut chars = body.chars();
    while let Some(c) = chars.next() {
        if c == '"' {
            return None;
        }
        if c != '\\' {
            out.push(c);
            continue;
        }
        match chars.next()? {
            'n' => out.push('\n'),
            't' => out.push('\t'),
            'r' => out.push('\r'),
            other => out.push(other),
        }
    }
    Some(out)
}

/// A form from the CLI arg, or from stdin when omitted or "-".
async fn read_form(form: Option<String>) -> Result<String> {
    match form {
        Some(form) if form != "-" => Ok(form),
        _ => {
            let mut buffer = String::new();
            tokio::io::stdin().read_to_string(&mut buffer).await?;
            Ok(buffer)
        }
    }
}

// ---- event readers (client side) -----------------------------------------

/// The read/wait request for `from`, starting at `cursor` or at `--after`.
fn reader_request(
    op: &str,
    id: &str,
    from: &ReadFrom,
    cursor: Option<&str>,
    after: Option<u64>,
) -> Value {
    let mut request = json!({ "op": op, "id": id, "text": !from.full });
    match cursor {
        Some(cursor) => request["cursor"] = json!(cursor),
        None => request["after"] = json!(after.unwrap_or(0)),
    }
    request
}

/// A session whose actor predates cursors answers a cursor read with an
/// unbound-symbol error.
fn predates_cursors(output: &str) -> bool {
    output.contains("unbound symbol: event-") || output.contains("unbound symbol: events-")
}

/// Print a reader result: the text after the `next lost` line, or with --full
/// the whole list. Fails if stdout is closed (e.g. `| head`): the caller then
/// must not acknowledge, so the firings are read again next time.
fn emit(output: &str, full: bool) -> std::io::Result<()> {
    use std::io::Write;
    let text = if full {
        format!("{output}\n")
    } else {
        let wire = unquote(output).unwrap_or_default();
        let body = wire.split_once('\n').map(|(_, body)| body).unwrap_or("");
        if body.is_empty() || body.ends_with('\n') {
            body.to_string()
        } else {
            format!("{body}\n")
        }
    };
    let mut stdout = std::io::stdout().lock();
    stdout.write_all(text.as_bytes())?;
    stdout.flush()
}

/// Request, check, and parse one reader result: (output, next, has firings).
async fn reader_round(port: u16, request: Value, full: bool) -> Result<(String, u64, bool)> {
    let (ok, output) = transport::request(port, request).await?;
    if !ok {
        anyhow::bail!("{output}");
    }
    let (next, _, has) = reader_head(&output, !full)
        .with_context(|| format!("unexpected reader output: {output}"))?;
    Ok((output, next, has))
}

async fn ack(port: u16, id: &str, cursor: &str, seq: Value) -> Result<()> {
    let (ok, output) = transport::request(
        port,
        json!({ "op": "ack", "id": id, "cursor": cursor, "seq": seq }),
    )
    .await?;
    if !ok {
        anyhow::bail!("{output}");
    }
    Ok(())
}

/// Print the result, then acknowledge it (unless --peek or --after). A failed
/// print exits 1 without acknowledging.
async fn print_and_ack(
    port: u16,
    id: &str,
    from: &ReadFrom,
    cursor: Option<&str>,
    output: &str,
    next: u64,
) -> Result<()> {
    if emit(output, from.full).is_err() {
        std::process::exit(1);
    }
    match cursor {
        Some(cursor) if !from.peek => ack(port, id, cursor, json!(next)).await,
        _ => Ok(()),
    }
}

fn fail(error: anyhow::Error) -> ! {
    eprintln!("{error:#}");
    std::process::exit(1);
}

async fn read(port: u16, id: String, from: ReadFrom) -> Result<()> {
    let cursor = from.cursor("read");
    let request = reader_request("read", &id, &from, cursor.as_deref(), from.after);
    match reader_round(port, request, from.full).await {
        Ok((output, next, _)) => {
            print_and_ack(port, &id, &from, cursor.as_deref(), &output, next).await
        }
        Err(error) if predates_cursors(&error.to_string()) => {
            eprintln!("theater-repl: session {id} predates event cursors; this read drains it");
            let request = json!({ "op": "read", "id": id, "text": !from.full });
            if from.full {
                send(port, request).await
            } else {
                send_raw(port, request).await
            }
        }
        Err(error) => fail(error),
    }
}

async fn wait_once(port: u16, id: String, from: ReadFrom, timeout: Option<u64>) -> Result<()> {
    let cursor = from.cursor("wait");
    let mut request = reader_request("wait", &id, &from, cursor.as_deref(), from.after);
    if let Some(seconds) = timeout {
        request["timeout_ms"] = json!(seconds.saturating_mul(1000));
    }
    match reader_round(port, request, from.full).await {
        Ok((_, _, false)) => std::process::exit(2),
        Ok((output, next, true)) => {
            print_and_ack(port, &id, &from, cursor.as_deref(), &output, next).await
        }
        Err(error) if predates_cursors(&error.to_string()) => fail(anyhow::anyhow!(
            "session {id} predates event cursors; use experiment/lib/wait-message for it"
        )),
        Err(error) => fail(error),
    }
}

/// A loop of waits. Each wait carries the previous batch's acknowledgement, so
/// a steady stream costs one request per batch; Ctrl-C acknowledges the last.
async fn follow(port: u16, id: String, from: ReadFrom, from_now: bool) -> Result<()> {
    let cursor = from.cursor("follow");
    let mut after = from.after;
    if from_now {
        match &cursor {
            Some(cursor) => ack(port, &id, cursor, json!("head"))
                .await
                .unwrap_or_else(|e| fail(e)),
            None => {
                let (ok, head) = transport::request(
                    port,
                    json!({ "op": "eval", "id": id, "form": "(event-head)" }),
                )
                .await?;
                after = Some(if ok { parse_seq(&head).unwrap_or(0) } else { 0 });
            }
        }
    }
    let stop = tokio::signal::ctrl_c();
    tokio::pin!(stop);
    let mut pending: Option<u64> = None;
    loop {
        let mut request = reader_request("wait", &id, &from, cursor.as_deref(), after);
        if let (Some(seq), false) = (pending, from.peek) {
            request["ack"] = json!(seq);
        }
        let round = tokio::select! {
            _ = &mut stop => {
                if let (Some(cursor), Some(seq), false) = (&cursor, pending, from.peek) {
                    let _ = ack(port, &id, cursor, json!(seq)).await;
                }
                return Ok(());
            }
            round = reader_round(port, request, from.full) => round,
        };
        match round {
            Ok((output, next, _)) => {
                if emit(&output, from.full).is_err() {
                    std::process::exit(1);
                }
                pending = cursor.as_ref().map(|_| next);
                if cursor.is_none() {
                    after = Some(next);
                }
            }
            Err(error) if predates_cursors(&error.to_string()) => {
                eprintln!(
                    "theater-repl: session {id} predates event cursors; this follow drains it"
                );
                return legacy_follow(port, id, from.full).await;
            }
            Err(error) => fail(error),
        }
    }
}

/// The pre-cursor follow: drain with poll-events once a second. Only for a
/// session whose actor predates cursors.
async fn legacy_follow(port: u16, id: String, full: bool) -> Result<()> {
    let stop = tokio::signal::ctrl_c();
    tokio::pin!(stop);
    loop {
        tokio::select! {
            _ = &mut stop => return Ok(()),
            _ = tokio::time::sleep(std::time::Duration::from_millis(1000)) => {
                let request = json!({ "op": "read", "id": id, "text": !full });
                let (ok, text) = transport::request(port, request).await?;
                if !ok {
                    eprintln!("{text}");
                    std::process::exit(1);
                }
                if !full {
                    print!("{}", raw_output(&text));
                    continue;
                }
                let text = text.trim();
                if !text.is_empty() && text != "()" {
                    println!("{text}");
                }
            }
        }
    }
}

// ---- the human REPL -------------------------------------------------------

/// Interactive stdin/stdout prompt against one private session.
async fn repl(loaded: Loaded, config: ReplConfig) -> Result<()> {
    if let Some(note) = &config.note {
        eprintln!("{note}");
    }
    let runtime = new_runtime(&loaded, &config).await?;
    let session = runtime
        .spawn_with_manifest((*loaded.actor.wasm).clone(), loaded.actor.manifest)
        .await?;
    eprintln!("Wisp Theater actor {} — :quit to exit", session.id);
    let result = async {
        let mut input = BufReader::new(tokio::io::stdin());
        let mut output = tokio::io::stdout();
        loop {
            output.write_all(b"wisp> ").await?;
            output.flush().await?;
            let Some(line) = transport::read_line(&mut input).await? else {
                break;
            };
            if line.trim() == ":quit" {
                break;
            }
            let value = match session.evaluate(&line).await {
                Ok(value) => value,
                Err(error) if error.is::<SessionEnded>() => return Err(error),
                // The session lives: this is the line's answer.
                Err(error) => format!("error: {error:#}"),
            };
            output.write_all(format!("{value}\n").as_bytes()).await?;
        }
        Ok::<(), anyhow::Error>(())
    }
    .await;
    // Said before the cleanup, which takes seconds and may fail on a dead actor.
    if let Err(error) = result {
        eprintln!("{error:#}\nstart a new one with: theater-repl repl");
        let _ = runtime.shutdown().await;
        std::process::exit(1);
    }
    session.shutdown().await?;
    runtime.shutdown().await
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn raw_output_prints_string_contents() {
        assert_eq!(raw_output(r#""a\nb""#), "a\nb\n");
        assert_eq!(raw_output(r#""say \"hi\"\t\\ok""#), "say \"hi\"\t\\ok\n");
        assert_eq!(raw_output(r#""done\n""#), "done\n");
        assert_eq!(raw_output(r#""""#), "");
    }

    #[test]
    fn raw_output_keeps_other_values() {
        assert_eq!(raw_output("42"), "42\n");
        assert_eq!(raw_output(r#"("x" 1)"#), "(\"x\" 1)\n");
        assert_eq!(raw_output("#<closure>"), "#<closure>\n");
        // Not one literal: quotes at both ends, but an unescaped one inside.
        assert_eq!(raw_output(r#""a" "b""#), "\"a\" \"b\"\n");
    }

    #[test]
    fn config_defaults_to_ephemeral_filesystem() {
        let c = ReplConfig::default();
        assert!(c.filesystem.root.is_none());
        assert!(c.filesystem.read && c.filesystem.write);
    }

    #[test]
    fn config_parses_filesystem_root_and_perms() {
        let c: ReplConfig =
            toml::from_str("[filesystem]\nroot = \"/srv/wisp-libs\"\nread = true\nwrite = false\n")
                .unwrap();
        assert_eq!(
            c.filesystem.root.unwrap().to_str().unwrap(),
            "/srv/wisp-libs"
        );
        assert!(c.filesystem.read);
        assert!(!c.filesystem.write);
    }

    #[test]
    fn config_http_section_sets_allowed_hosts() {
        let c: ReplConfig = toml::from_str("").unwrap();
        assert!(c.http.is_none());
        let c: ReplConfig =
            toml::from_str("[http]\nallowed_hosts = [\"api.weather.gov\"]\n").unwrap();
        assert_eq!(c.http.unwrap().allowed_hosts, ["api.weather.gov"]);
        let c: ReplConfig = toml::from_str("[http]\n").unwrap();
        assert!(c.http.unwrap().allowed_hosts.is_empty());
    }

    #[test]
    fn config_keys_section_names_the_directory() {
        let c: ReplConfig = toml::from_str("").unwrap();
        assert!(c.keys.is_none());
        let c: ReplConfig = toml::from_str("[keys]\ndir = \"/k\"\n").unwrap();
        assert_eq!(c.keys.unwrap().dir, PathBuf::from("/k"));
        assert!(toml::from_str::<ReplConfig>("[keys]\n").is_err());
        let c: ReplConfig =
            toml::from_str("[tcp.server_tls]\ncert = \"/c\"\nkey = \"/k\"\n").unwrap();
        assert_eq!(c.tcp.unwrap().server_tls.unwrap().cert, PathBuf::from("/c"));
        assert!(toml::from_str::<ReplConfig>("[tcp.server_tls]\ncert = \"/c\"\n").is_err());
        // client_tls: a CA file only; there is no skip_verify to set (field 0268, lux)
        let c: ReplConfig = toml::from_str("[tcp.client_tls]\nca_cert = \"/ca.pem\"\n").unwrap();
        let tcp = c.tcp.unwrap();
        assert!(tcp.server_tls.is_none());
        assert_eq!(tcp.client_tls.unwrap().ca_cert, PathBuf::from("/ca.pem"));
        assert!(toml::from_str::<ReplConfig>("[tcp.client_tls]\nskip_verify = true\n").is_err());
        assert!(
            toml::from_str::<ReplConfig>(
                "[tcp.client_tls]\nca_cert = \"/a\"\nskip_verify = true\n"
            )
            .is_err()
        );
    }

    #[test]
    fn config_empty_filesystem_table_keeps_defaults() {
        let c: ReplConfig = toml::from_str("[filesystem]\n").unwrap();
        assert!(c.filesystem.root.is_none());
        assert!(c.filesystem.read && c.filesystem.write);
    }

    #[test]
    fn expand_tilde_rewrites_leading_home() {
        // SAFETY: single-threaded test setting an env var for the expansion check.
        unsafe { std::env::set_var("HOME", "/home/tester") };
        assert_eq!(
            expand_tilde(PathBuf::from("~/wisp/lib")),
            PathBuf::from("/home/tester/wisp/lib")
        );
        assert_eq!(
            expand_tilde(PathBuf::from("/abs/path")),
            PathBuf::from("/abs/path")
        );
    }
}
