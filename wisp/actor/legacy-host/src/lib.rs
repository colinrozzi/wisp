pub mod bundle;
pub mod chain;
pub mod deaths;
pub mod eval_session;
pub mod events;
pub mod gate;
pub mod granite_crypto;
pub mod health;
pub mod lineage;
pub mod sessions;
pub mod source;
pub mod theater_host;
pub mod transport;

pub use eval_session::EvalSession;
pub use theater_host::TheaterHost;

/// The actor's public evaluation export (theater:simple/wisp.evaluate).
pub const EVALUATE: &str = "theater:simple/wisp.evaluate";
/// The same with its answer as data, an [`Evaluation`]. An older interpreter lacks it.
pub const EVALUATE_DATA: &str = "theater:simple/wisp.evaluate-data";
/// How a start file named by initial_state went (actor-main.wisp): "", "ready" or
/// "failed REASON". Every interpreter has it, packages without evaluate too (0305).
pub const START_OUTCOME: &str = "theater:simple/wisp.start-outcome";

use anyhow::{Context, Result};
use std::collections::BTreeMap;
use std::sync::Arc;
use theater::actor::handle::ActorHandle;
use theater::actor::types::ActorError;
use theater::chain::ChainEvent;
use theater::handler::HandlerRegistry;
use theater::messages::{TheaterCommand, default_init_state};
use theater::pack_bridge::Value;
use theater::theater_runtime::TheaterRuntime;
use theater::utils::ResourceCache;
use theater::{ManifestConfig, TheaterId};
use tokio::sync::{mpsc, oneshot};

pub const MANIFEST: &str = include_str!("../../manifest.toml");

/// The keepalive actor (src/keepalive.wisp, compiled): see [`Runtime::new`].
const KEEPALIVE_WASM: &[u8] = include_bytes!("keepalive.wasm");
const KEEPALIVE_MANIFEST: &str =
    "name = \"theater-repl-keepalive\"\nversion = \"0.1.0\"\npackage = \"keepalive.wasm\"\n";

/// How the REPL actor's filesystem capability is granted. The default is the
/// historical behavior: an ephemeral sandbox in the `serve` cwd. A configured
/// `root` makes the sandbox a real, persistent directory, so `require` can load
/// libraries from disk across sessions. This is the human granting the actor its
/// filesystem capability — the role an actor manifest plays in real Theater.
pub struct FsAccess {
    pub root: Option<std::path::PathBuf>,
    pub read: bool,
    pub write: bool,
}

impl Default for FsAccess {
    fn default() -> Self {
        Self {
            root: None,
            read: true,
            write: true,
        }
    }
}

/// Which hosts the REPL actor's http-client capability may reach: an exact
/// match on the URL's host (no port, no wildcard), as Theater's handler checks
/// it. The default is the historical seed list; a config `[http]` section
/// replaces it.
pub struct HttpAccess {
    pub allowed_hosts: Vec<String>,
}

impl Default for HttpAccess {
    fn default() -> Self {
        Self {
            allowed_hosts: [
                "example.com",
                "api.github.com",
                "httpbin.org",
                "raw.githubusercontent.com",
            ]
            .map(String::from)
            .to_vec(),
        }
    }
}

/// The capabilities the human grants the REPL actor (the role an actor
/// manifest plays in real Theater).
#[derive(Default)]
pub struct Grants {
    pub fs: FsAccess,
    pub http: HttpAccess,
    /// `[keys]`: the directory theater:simple/keys keeps keys in (0305). Which an actor
    /// may use is its manifest's keys block: none without one.
    pub keys: theater_handler_keys::KeysHandlerConfig,
    pub tcp: theater_handler_tcp::TcpHandlerConfig,
    /// `[rpc]`: which actors may `call` a session, or an actor it spawns, whose manifest
    /// doesn't say. Unset, the default: any, so an app's actors can call each other
    /// (ticket t-175359).
    pub rpc: theater_handler_rpc::RpcHandlerConfig,
    /// Whether actors may use podman (config.toml `[podman]`); off by default.
    pub podman: bool,
    /// Packages by name: an actor that spawns a child whose manifest's `package` is
    /// one of these names gets these bytes (theater #263's `with_built_in`), not a
    /// file. The daemon gives its own interpreter, as [`BUILT_IN_PACKAGE`], and its
    /// config's `[packages]`. Only the host sets it.
    pub packages: BTreeMap<String, Arc<Vec<u8>>>,
}

/// A manifest's `package` that means the daemon's own interpreter: for a
/// boot-list service (wisp #151) and for a child an actor spawns.
pub const BUILT_IN_PACKAGE: &str = "built-in";

pub struct Runtime {
    pub commands: mpsc::UnboundedSender<TheaterCommand>,
    /// The session directory (the runtime's interpreter actors, plus the daemon's
    /// notes); readable by every actor via `wisp-sessions`.
    pub sessions: sessions::Sessions,
    /// Each session's newest trigger-firing seq, for `wait` and `follow`.
    pub events: events::EventWatch,
    /// One notice per actor that stops, from a global chain subscription made
    /// before anything was spawned. The daemon takes it, once, to supervise its
    /// boot-list services.
    pub deaths: std::sync::Mutex<Option<mpsc::UnboundedReceiver<deaths::Death>>>,
    /// Actors that have terminated, left out of the directory even while the
    /// runtime still lists them (see [`deaths`]).
    pub dead: deaths::Dead,
    /// What every actor is doing, from a second global chain subscription
    /// (see [`health`]), for `inspect`.
    pub health: health::Health,
    /// Who spawned each actor and when, from the runtime's spawn
    /// notifications (see [`lineage`]), for `inspect`.
    pub lineage: lineage::Lineage,
    /// The keepalive actor (see [`Runtime::new`]): in `(list-actors)`, never a
    /// session.
    pub keepalive: TheaterId,
    task: tokio::task::JoinHandle<Result<()>>,
}

impl Runtime {
    pub async fn new(bundle: source::SourceBundle, grants: Grants) -> Result<Self> {
        Self::with_chain(bundle, grants, None, None).await
    }

    /// A runtime that replays `replay` (a chain recorded earlier) instead of
    /// calling the real handlers, and sends every chain event to `chain`. Theater's
    /// replay interceptor answers each host call from the recording, so every
    /// handler is still registered (the actor's imports must link).
    pub async fn with_chain(
        bundle: source::SourceBundle,
        grants: Grants,
        replay: Option<Vec<ChainEvent>>,
        chain: Option<mpsc::Sender<(TheaterId, ChainEvent)>>,
    ) -> Result<Self> {
        let Grants {
            fs,
            http,
            keys,
            tcp,
            rpc,
            podman,
            packages,
        } = grants;
        let (commands, rx) = mpsc::unbounded_channel();
        let mut handlers = HandlerRegistry::new();
        handlers.register(bundle);
        let dead = deaths::Dead::default();
        let sessions = sessions::Sessions::new(commands.clone(), dead.clone());
        handlers.register(sessions.clone());
        let events = events::EventWatch::default();
        handlers.register(events.clone());
        handlers.register(chain::ChainRecorder::new(commands.clone()));
        handlers.register(theater_handler_keys::KeysHandler::new(keys));
        // OS randomness (getrandom), recorded on the chain like every host call
        handlers.register(theater_handler_random::RandomHandler::new(
            Default::default(),
        ));
        // Who may call an actor whose manifest doesn't say. A spawned actor
        // inherits its spawner's rule and may only narrow it (theater #251, #252).
        handlers.register(theater_handler_rpc::RpcHandler::with_config(
            commands.clone(),
            rpc,
        ));
        // Per-interface handlers the local runtime provides. Each is one line;
        // real Theater deployments enable handlers via the actor manifest.
        handlers.register(theater_handler_self::SelfHandler::new(
            theater_handler_self::SelfHostConfig {},
            commands.clone(),
            None,
        ));
        handlers.register(theater_handler_store::StoreHandler::new(
            theater_handler_store::StoreHandlerConfig::default(),
            None,
        ));
        // Grant the REPL full runtime control so it can manage other actors.
        let mut runtime_handler = theater_handler_runtime::RuntimeHandler::new(
            theater_handler_runtime::RuntimeHostConfig {},
            Some(theater::config::permissions::RuntimePermissions {
                inspect: true,
                mutate: true,
                children: true,
                built_in_only: false,
            }),
        );
        for (name, wasm) in packages {
            runtime_handler = runtime_handler.with_built_in(name, wasm);
        }
        handlers.register(runtime_handler);
        // Inter-actor messaging (shares one background router across actors).
        handlers.register(theater_handler_message_server::MessageServerHandler::new(
            Some(theater::config::permissions::MessageServerPermissions),
            theater_handler_message_server::MessageRouter::new(),
        ));
        // Periodic ticks + wall clock.
        handlers.register(theater_handler_timer::TimerHandler::new(
            theater_handler_timer::TimerHandlerConfig::default(),
        ));
        // WAT -> wasm assembly (wisp:assembler/runtime).
        handlers.register(theater_handler_assembler::AssemblerHandler::new());
        // Filesystem access. With a configured root the sandbox is that real
        // directory (persistent across sessions); with none it falls back to the
        // historical ephemeral sandbox in the `serve` cwd. `new_dir` is only true in
        // the ephemeral case — a configured root is used as-is, not replaced.
        let fs_ephemeral = fs.root.is_none();
        let fs_path = fs.root.clone().or_else(|| std::env::current_dir().ok());
        handlers.register(theater_handler_filesystem::FileSystemHandler::new(
            theater::config::actor_manifest::FileSystemHandlerConfig {
                path: fs_path,
                new_dir: Some(fs_ephemeral),
                allowed_commands: None,
            },
            Some(theater::config::permissions::FileSystemPermissions {
                read: fs.read,
                write: fs.write,
                execute: false,
                allowed_commands: None,
                new_dir: Some(fs_ephemeral),
                allowed_paths: Some(vec!["/".to_string()]),
                write_paths: None,
            }),
        ));
        // Terminal stdio + tty control.
        handlers.register(theater_handler_terminal::TerminalHandler::new(
            theater_handler_terminal::TerminalHandlerConfig::default(),
        ));
        // Outbound HTTP. allowed_hosts is an exact-match allowlist (no wildcard),
        // from config `[http]` or the default seed list (see [`HttpAccess`]).
        handlers.register(theater_handler_http_client::HttpClientHandler::new(
            theater::config::actor_manifest::HttpClientHandlerConfig {
                allowed_hosts: http.allowed_hosts,
            },
        ));
        // Raw TCP + UDP sockets and Podman container control.
        handlers.register(theater_handler_tcp::TcpHandler::new(tcp));
        handlers.register(theater_handler_udp::UdpHandler::new(
            theater_handler_udp::UdpHandlerConfig::default(),
        ));
        // Native OS processes (pipes + PTY). Default config = any program,
        // unlimited, inherit env — the permissive dev-REPL stance the other
        // handlers take; isolation comes from WHAT you spawn, not this handler.
        handlers.register(theater_handler_process::ProcessHandler::new(
            theater_handler_process::ProcessHandlerConfig::default(),
        ));
        // Podman can bind-mount any host path the daemon's user can read (keys,
        // secrets), so it is off unless config.toml has [podman], and a child
        // can be given enabled = false under one that has it (0156).
        handlers.register(gate::Gated::new(
            theater_handler_podman::PodmanHandler::new(
                theater_handler_podman::PodmanHandlerConfig {},
            ),
            "enabled",
            "theater:simple/podman",
            &["run", "stop", "rm", "list"],
            podman,
        ));
        // Lifecycle relationships: link (fate-sharing) + monitor (watch another
        // actor's chain, delivered to handle-actor-event). Self-service — the
        // runtime forces subscriber = caller.
        // monitor names any actor and hears how it ended, so a child can be given
        // monitor = false (0156); link only ever stops the linker.
        handlers.register(gate::Gated::new(
            theater_handler_lifecycle::LifecycleHandler::new(commands.clone()),
            "monitor",
            "theater:simple/lifecycle",
            &["link", "unlink", "monitor", "monitor-filtered", "unmonitor"],
            true,
        ));
        sessions.set_types(
            handlers
                .get_handlers()
                .iter()
                .map(|handler| handler.name().to_string())
                .collect(),
        );
        if let Some(events) = replay {
            handlers.set_replay_chain(events);
        }
        let mut runtime = TheaterRuntime::new(
            commands.clone(),
            rx,
            handlers,
            Arc::new(ResourceCache::new()),
            theater_native::TokioSpawn,
        )
        .await?;
        if let Some(tx) = chain {
            runtime.add_global_subscription(tx);
        }
        let (subscriber, deaths) = deaths::subscription(dead.clone());
        runtime.add_global_subscription(subscriber);
        let health = health::Health::default();
        runtime.add_global_subscription(health.subscription());
        // (queued before the loop runs, so before the first spawn)
        let lineage = lineage::Lineage::watch(&commands)?;
        let task = tokio::spawn(async move { runtime.run().await });
        let runtime = Self {
            commands,
            sessions,
            events,
            deaths: std::sync::Mutex::new(Some(deaths)),
            dead,
            health,
            lineage,
            keepalive: TheaterId::generate(),
            task,
        };
        // The runtime exits once its last actor is finalized (theater
        // `theater_runtime.rs`, the `ActorShutdownComplete` arm), and the
        // daemon would go on serving with no runtime. One actor that never
        // stops keeps it up; it is not an interpreter, so not a session.
        let keepalive = runtime
            .spawn_named(
                KEEPALIVE_WASM.to_vec(),
                ManifestConfig::from_toml_str(KEEPALIVE_MANIFEST)?,
                "theater-repl-keepalive".into(),
            )
            .await
            .context("starting the keepalive actor")?
            .id;
        Ok(Self {
            keepalive,
            ..runtime
        })
    }

    pub async fn spawn(&self, wasm: Vec<u8>) -> Result<Session> {
        self.spawn_with_manifest(wasm, ManifestConfig::from_toml_str(MANIFEST)?)
            .await
    }

    pub async fn spawn_with_manifest(
        &self,
        wasm: Vec<u8>,
        manifest: ManifestConfig,
    ) -> Result<Session> {
        let name = manifest.name.clone();
        self.spawn_named(wasm, manifest, name).await
    }

    /// Spawn an actor under the runtime name `name` (the manifest keeps its own).
    /// The runtime holds the name, so `find` reaches the actor by it.
    pub async fn spawn_named(
        &self,
        wasm: Vec<u8>,
        manifest: ManifestConfig,
        name: String,
    ) -> Result<Session> {
        // The manifest's initial_state, as the runtime handler's spawn gives it, so a
        // session started from a manifest (`new --manifest`, a boot-list service)
        // runs its start file and gets its args, as a spawned child does (0290).
        let init_state = manifest
            .initial_state
            .as_ref()
            .map(|s| theater::pack_bridge::Value::String(s.clone()))
            .unwrap_or_else(default_init_state);
        let (response_tx, response_rx) = oneshot::channel();
        self.commands.send(TheaterCommand::SpawnActor {
            wasm_bytes: wasm,
            name: Some(name),
            manifest: Some(manifest),
            init_state,
            response_tx,
            subscription_tx: None,
            parent_id: None,
        })?;
        let id = response_rx.await??;
        self.attach(id).await
    }

    /// Every interpreter actor in the runtime; see [`interpreters`].
    pub async fn interpreters(&self) -> Result<Vec<Interpreter>> {
        interpreters(&self.commands, &self.dead).await
    }

    /// What actor `id` uses (theater's `GetActorUsage`: its linear memory,
    /// the calls made into it and their wall time), read from the runtime
    /// without asking the actor. None once it has stopped.
    pub async fn usage(&self, id: TheaterId) -> Option<theater::actor::usage::ActorUsage> {
        let (response_tx, response_rx) = oneshot::channel();
        self.commands
            .send(TheaterCommand::GetActorUsage {
                actor_id: id,
                response_tx,
            })
            .ok()?;
        response_rx.await.ok().flatten()
    }

    /// Every live actor but the keepalive, interpreters or not, in id order,
    /// each with whether it is an interpreter.
    pub async fn actors(&self) -> Result<Vec<(Interpreter, bool)>> {
        let mut found = actors(&self.commands, &self.dead).await?;
        found.retain(|(actor, _)| actor.id != self.keepalive);
        Ok(found)
    }

    /// The interpreter actor `target` names: a full actor id, an id prefix, or a
    /// runtime actor name (`new NAME` gives that name; `spawn-actor` gives the
    /// manifest's). A name or prefix that matches several actors is an error.
    pub async fn find(&self, target: &str) -> Result<Session> {
        let interpreters = self.interpreters().await?;
        let id = resolve(&interpreters, target)?.id;
        self.attach(id).await
    }

    /// A `Session` for a running actor, by id.
    pub async fn attach(&self, id: TheaterId) -> Result<Session> {
        let (response_tx, response_rx) = oneshot::channel();
        self.commands.send(TheaterCommand::GetActorHandle {
            actor_id: id,
            response_tx,
        })?;
        let handle = response_rx
            .await?
            .with_context(|| format!("actor {id} has stopped"))?;
        Ok(Session {
            id,
            handle,
            commands: self.commands.clone(),
        })
    }

    pub async fn shutdown(self) -> Result<()> {
        // Theater may already have exited after its last actor stopped.
        let _ = self.commands.send(TheaterCommand::ShutdownRuntime);
        tokio::time::timeout(std::time::Duration::from_secs(15), self.task).await???;
        Ok(())
    }
}

/// An interpreter actor as the runtime describes it.
#[derive(Clone, Debug)]
pub struct Interpreter {
    pub id: TheaterId,
    /// The runtime's name for the actor.
    pub name: String,
}

/// Every interpreter actor in the runtime (any actor that exports
/// `theater:simple/wisp.evaluate`), in id order, apart from those `dead` says
/// have terminated. The runtime is the directory: this asks it each time.
pub async fn interpreters(
    commands: &mpsc::UnboundedSender<TheaterCommand>,
    dead: &deaths::Dead,
) -> Result<Vec<Interpreter>> {
    Ok(actors(commands, dead)
        .await?
        .into_iter()
        .filter_map(|(actor, wisp)| wisp.then_some(actor))
        .collect())
}

/// Every actor in the runtime, apart from those `dead` says have terminated,
/// in id order, each with whether it is an interpreter.
pub async fn actors(
    commands: &mpsc::UnboundedSender<TheaterCommand>,
    dead: &deaths::Dead,
) -> Result<Vec<(Interpreter, bool)>> {
    let (response_tx, response_rx) = oneshot::channel();
    commands.send(TheaterCommand::GetActors { response_tx })?;
    let actors = response_rx.await??;
    dead.prune(&actors.iter().map(|(id, _, _)| *id).collect::<Vec<_>>());
    let mut found = Vec::new();
    for (id, name, _) in actors {
        if dead.contains(&id) {
            continue;
        }
        // Served from the runtime's metadata cache: no call into the actor, so
        // this is safe from inside an actor's own host call.
        let (response_tx, response_rx) = oneshot::channel();
        commands.send(TheaterCommand::GetActorMetadata {
            actor_id: id,
            response_tx,
        })?;
        // None: the actor stopped between the two questions.
        if let Some(metadata) = response_rx.await? {
            found.push((Interpreter { id, name }, exports(&metadata.arena, EVALUATE)));
        }
    }
    found.sort_by_key(|(actor, _)| actor.id.to_string());
    Ok(found)
}

/// Does this package metadata export `name`, an `interface.function`?
fn exports(arena: &theater::pack_bridge::Arena, name: &str) -> bool {
    let (interface, function) = name.rsplit_once('.').expect("an export is iface.fn");
    arena
        .children
        .iter()
        .filter(|section| section.name == "exports")
        .flat_map(|section| &section.children)
        .filter(|exported| exported.name == interface)
        .any(|exported| exported.functions.iter().any(|f| f.name == function))
}

/// Pick the interpreter `target` names. A full id wins; then an exact name; then
/// an id prefix. Several matches at the chosen level is an error that lists them.
pub fn resolve<'a>(interpreters: &'a [Interpreter], target: &str) -> Result<&'a Interpreter> {
    if target.is_empty() {
        anyhow::bail!("no session given");
    }
    if let Some(exact) = interpreters.iter().find(|i| i.id.to_string() == target) {
        return Ok(exact);
    }
    let by_name: Vec<_> = interpreters.iter().filter(|i| i.name == target).collect();
    let shared_name = by_name.len() > 1;
    let matches = if by_name.is_empty() {
        interpreters
            .iter()
            .filter(|i| i.id.to_string().starts_with(target))
            .collect()
    } else {
        by_name
    };
    match matches.as_slice() {
        [] => anyhow::bail!("no such session: {target}"),
        [one] => Ok(one),
        several => {
            let listed: Vec<String> = several
                .iter()
                .map(|i| format!("{} ({})", i.id, i.name))
                .collect();
            // spawn-actor names an actor after its manifest, so every spawn of
            // one manifest shares a name.
            let hint = if shared_name {
                " (spawn-actor names an actor after its manifest's `name`; give \
                 each manifest its own name to address it by name)"
            } else {
                ""
            };
            anyhow::bail!(
                "{target} matches {} sessions, use an id: {}{hint}",
                several.len(),
                listed.join(", ")
            )
        }
    }
}

/// The shortest id prefix (at least 8 characters) that names `id` alone among
/// `interpreters`: what `list` shows and `new` prints.
pub fn short_id(interpreters: &[Interpreter], id: &TheaterId) -> String {
    let full = id.to_string();
    let others: Vec<String> = interpreters
        .iter()
        .filter(|i| i.id != *id)
        .map(|i| i.id.to_string())
        .collect();
    let len = (8..full.len())
        .find(|&len| !others.iter().any(|other| other.starts_with(&full[..len])))
        .unwrap_or(full.len());
    full[..len].to_string()
}

/// The session's actor is gone, and everything defined in it: Theater never runs
/// a trapped actor again (its PRINCIPLES.md). Any other error from
/// [`Session::evaluate`] leaves the session running.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SessionEnded {
    /// This evaluation trapped, or one it was queued behind did.
    Trapped,
    /// It was stopped, or had already ended.
    Stopped,
}

impl SessionEnded {
    fn from_error(error: &ActorError) -> Option<Self> {
        match error {
            ActorError::Internal(_) | ActorError::Panicked(_) => Some(Self::Trapped),
            ActorError::ChannelClosed | ActorError::ShuttingDown => Some(Self::Stopped),
            _ => None,
        }
    }
}

impl std::fmt::Display for SessionEnded {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Self::Trapped => {
                "session ended: the interpreter trapped (for example, out of memory or \
                 over the time limit); its definitions are gone"
            }
            Self::Stopped => "session ended: it has stopped; its definitions are gone",
        })
    }
}

impl std::error::Error for SessionEnded {}

/// What an evaluation gave, as data.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Evaluation {
    /// What [`Session::evaluate`] answers.
    pub text: String,
    pub failed: bool,
    /// The value's type. None when it failed, or the interpreter doesn't say.
    pub ty: Option<String>,
    /// Where it failed, as far as that is known.
    pub place: Place,
}

/// Where an error happened: a position (from 1) in `file`, or in the code that was
/// evaluated when that is None, and the function and module that made it.
#[derive(Clone, Debug, Default, PartialEq, serde::Serialize)]
pub struct Place {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub file: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub line: Option<i32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub column: Option<i32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub function: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub module: Option<String>,
}

impl Evaluation {
    /// From text alone, for an interpreter that gives no more.
    fn of_text(text: String) -> Self {
        Self {
            failed: text.starts_with("error:"),
            text,
            ..Self::default()
        }
    }

    /// The record `evaluate-data` returns (evaluator.wisp).
    fn from_record(fields: Vec<(String, Value)>) -> Result<Self> {
        let mut found = Self::default();
        for (name, value) in fields {
            let some = |text: String| Some(text).filter(|text| !text.is_empty());
            match (name.as_str(), value) {
                ("text", Value::String(text)) => found.text = text,
                ("failed", Value::Bool(failed)) => found.failed = failed,
                ("type", Value::String(ty)) => found.ty = some(ty),
                ("file", Value::String(file)) => found.place.file = some(file),
                ("line", Value::S32(n)) => found.place.line = Some(n).filter(|n| *n > 0),
                ("column", Value::S32(n)) => found.place.column = Some(n).filter(|n| *n > 0),
                ("function", Value::String(name)) => found.place.function = some(name),
                ("module", Value::String(name)) => found.place.module = some(name),
                (name, value) => anyhow::bail!("unexpected evaluation field {name}: {value:?}"),
            }
        }
        Ok(found)
    }
}

pub struct Session {
    pub id: TheaterId,
    pub handle: ActorHandle,
    commands: mpsc::UnboundedSender<TheaterCommand>,
}

/// The longest input a session is sent.
const MAX_SOURCE: usize = 65536;

fn too_long() -> String {
    format!("error: input exceeds {MAX_SOURCE} bytes")
}

impl Session {
    /// How this actor's start file went: "", "ready" or "failed REASON".
    pub async fn start_outcome(&self) -> Result<String> {
        match self
            .handle
            .call_function(START_OUTCOME.into(), Value::Tuple(vec![]))
            .await?
        {
            Value::String(output) => Ok(output),
            other => anyhow::bail!("unexpected start-outcome result: {other:?}"),
        }
    }

    pub async fn evaluate(&self, source: &str) -> Result<String> {
        if source.len() > MAX_SOURCE {
            return Ok(too_long());
        }
        match self.call(EVALUATE, source).await? {
            Value::String(output) => Ok(output),
            other => anyhow::bail!("unexpected evaluator result: {other:?}"),
        }
    }

    /// [`Self::evaluate`], with the value's type or the error's place.
    pub async fn evaluate_data(&self, source: &str) -> Result<Evaluation> {
        if source.len() > MAX_SOURCE {
            return Ok(Evaluation::of_text(too_long()));
        }
        // A session can run any interpreter (`new --manifest`), so ask first.
        let (response_tx, response_rx) = oneshot::channel();
        self.commands.send(TheaterCommand::GetActorMetadata {
            actor_id: self.id,
            response_tx,
        })?;
        let metadata = response_rx.await?.ok_or(SessionEnded::Stopped)?;
        if !exports(&metadata.arena, EVALUATE_DATA) {
            return Ok(Evaluation::of_text(self.evaluate(source).await?));
        }
        match self.call(EVALUATE_DATA, source).await? {
            Value::Record { fields, .. } => Evaluation::from_record(fields),
            other => anyhow::bail!("unexpected evaluator result: {other:?}"),
        }
    }

    async fn call(&self, function: &str, source: &str) -> Result<Value> {
        self.handle
            .call_function(function.into(), Value::String(source.into()))
            .await
            .map_err(|error| match SessionEnded::from_error(&error) {
                Some(ended) => ended.into(),
                None => error.into(),
            })
    }

    pub async fn shutdown(self) -> Result<()> {
        self.stop().await
    }

    /// Stop the session's actor by reference. The daemon holds sessions in a shared
    /// registry (`Arc<Session>`), so it cannot consume `self` to shut one down.
    pub async fn stop(&self) -> Result<()> {
        // Ask the runtime to remove the actor as well as stop its task loops.
        let (response_tx, response_rx) = oneshot::channel();
        self.commands.send(TheaterCommand::StopActor {
            actor_id: self.id,
            response_tx,
        })?;
        tokio::time::timeout(std::time::Duration::from_secs(15), response_rx).await???;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn interp(id: &str, name: &str) -> Interpreter {
        Interpreter {
            id: TheaterId::parse(id).unwrap(),
            name: name.into(),
        }
    }

    fn found(all: &[Interpreter], target: &str) -> String {
        match resolve(all, target) {
            Ok(i) => i.name.clone(),
            Err(e) => format!("error: {e}"),
        }
    }

    #[test]
    fn resolve_by_id_prefix_and_name() {
        let all = [
            interp("0512410b-a31c-465f-8629-ac2e52315a72", "iris"),
            interp("058b0eef-09b0-4014-ac88-d9e76f6c7f27", "claude"),
            interp("058b1111-09b0-4014-ac88-d9e76f6c7f27", "claude"),
        ];
        assert_eq!(found(&all, "0512410b-a31c-465f-8629-ac2e52315a72"), "iris");
        assert_eq!(found(&all, "0512410b"), "iris");
        assert_eq!(found(&all, "051"), "iris");
        assert_eq!(found(&all, "iris"), "iris");
        assert!(found(&all, "058b").contains("matches 2 sessions"));
        assert!(found(&all, "claude").contains("matches 2 sessions"));
        assert_eq!(found(&all, "058b0eef"), "claude");
        assert_eq!(found(&all, "nobody"), "error: no such session: nobody");
        assert_eq!(found(&all, ""), "error: no session given");
    }

    #[test]
    fn a_name_beats_an_id_prefix() {
        let all = [
            interp("abcd0000-a31c-465f-8629-ac2e52315a72", "x"),
            interp("12345678-09b0-4014-ac88-d9e76f6c7f27", "abcd"),
        ];
        assert_eq!(found(&all, "abcd"), "abcd");
    }

    #[test]
    fn short_id_grows_until_unique() {
        let all = [
            interp("058b0eef-09b0-4014-ac88-d9e76f6c7f27", "a"),
            interp("058b0eef-1111-4014-ac88-d9e76f6c7f27", "b"),
            interp("0512410b-a31c-465f-8629-ac2e52315a72", "c"),
        ];
        assert_eq!(short_id(&all, &all[0].id), "058b0eef-0");
        assert_eq!(short_id(&all, &all[2].id), "0512410b");
    }
}
