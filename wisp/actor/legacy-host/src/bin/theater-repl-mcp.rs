//! `theater-repl-mcp`: theater-repl for an agent, as an MCP server on stdin and stdout.
//!
//! It is a program on top of the daemon, as the `theater-repl` command is: it speaks the
//! daemon's protocol ([`transport`]). Which project and which session come from
//! `theater-repl project`, asked before every call: that command finds the
//! `.theater-repl.toml` above the current folder, or takes the folder itself, so those
//! rules live in one place.
//!
//! The daemon is this program's own child ([`Daemon`]), started at the first
//! call that needs it, and again, with empty sessions, if it has gone down since. It ends
//! when this program does, which is when the client does, and is shared with no other
//! server. Where `$THEATER_REPL_PORT` names a daemon, that one is used and none is started.
//!
//! MCP over stdio is JSON-RPC 2.0, one message a line. Each request is a task of its own on
//! one thread, so a long evaluation holds up nothing but the evaluations behind it in the
//! same session, which run in the order they came.
use anyhow::{Context, Result, bail};
use serde_json::{Map, Value, json};
use std::cell::RefCell;
use std::collections::HashMap;
use std::io::Write;
use std::path::PathBuf;
use std::process::Stdio;
use std::rc::Rc;
use std::sync::Arc;
use std::time::Duration;
use tokio::io::{AsyncBufReadExt, BufReader};
use tokio::process::{Child, ChildStdin, Command};
use tokio::sync::Mutex;
use tokio::time::timeout;
use wisp_interpreter_actor::transport;

const VERSION: &str = env!("THEATER_REPL_VERSION");

/// The protocol versions it speaks, newest first. (2025-03-26 is left out: it has servers
/// take batches, which no other version does.)
const PROTOCOLS: &[&str] = &["2025-11-25", "2025-06-18", "2024-11-05"];

const USAGE: &str = "\
theater-repl-mcp: an MCP server for theater-repl, on stdin and stdout

An MCP client starts it, in the folder it works in: that is what sessions read and write. A
.theater-repl.toml there, or in a folder above, is settings and is optional. For Claude Code:

  claude mcp add theater-repl -- theater-repl-mcp

It starts the folder's daemon (theater-repl serve) as its own child, at the first call, and
the daemon and its sessions end when it does. Two clients in one folder each have their own:
the first gets the folder's port, where the theater-repl command looks, and the next a free
one, which the sessions tool gives.

Tools: eval, help, sessions, inspect, reload.
Options: version, help";

const INSTRUCTIONS: &str = "\
A live Wisp session (a small Lisp) that runs as a Theater actor and drives the Theater \
runtime. What eval defines stays for the next eval, until this server ends: the sessions are \
its own and end with it, and the next one starts empty, so keep what matters in files. It is \
a workspace, not a host: anything that has to stay up has to run outside it. Files are read from the project's \
folder, which is the one this runs in unless a .theater-repl.toml above says otherwise: (require NAME \"path.wisp\") loads a module, and reload re-reads it after an edit. \
Wisp isn't Scheme: ask help for a name's signature before guessing.";

fn tools() -> Value {
    let session = json!({
        "type": "string",
        "description": "A session's name or id. Leave it out for the project's own session."
    });
    json!([
        {
            "name": "eval",
            "description": "Evaluate Wisp code in a live session, and get the last form's value and its type, or an error and where it happened (line and column in the code or in the file named, and the function and module). Definitions stay for later calls. A string's value is its text; any other is printed as Wisp.",
            "inputSchema": {
                "type": "object",
                "properties": {
                    "code": { "type": "string", "description": "One or more forms, as they would be in a file." },
                    "session": session,
                },
                "required": ["code"],
                "additionalProperties": false,
            },
        },
        {
            "name": "help",
            "description": "What a function is called with and gives back, and the module that provides it: a host verb (fs-read), a builtin (string-append), or one defined or required in the session. Without a name, the catalog of every host verb and builtin. The names tcp, triggers and modules are guides.",
            "inputSchema": {
                "type": "object",
                "properties": {
                    "name": { "type": "string", "description": "One name, such as fs-read, or a guide." },
                    "module": { "type": "string", "description": "Only the catalog of this module, such as filesystem or theater:simple/filesystem, or wisp for the language's own functions." },
                    "session": session,
                },
                "additionalProperties": false,
            },
            "annotations": { "readOnlyHint": true },
        },
        {
            "name": "sessions",
            "description": "The sessions running in the project's daemon, which is this server's own, and which is the project's own session. Also the daemon's port, for the theater-repl command (theater-repl -p PORT eval SESSION FORM), and its log.",
            "inputSchema": { "type": "object", "properties": {}, "additionalProperties": false },
            "annotations": { "readOnlyHint": true },
        },
        {
            "name": "inspect",
            "description": "How a session is doing: the files it has read with their sha256, uptime, whether it is busy, messages, errors, timers, sockets, memory and steps. It answers while the session is busy.",
            "inputSchema": {
                "type": "object",
                "properties": { "session": session },
                "additionalProperties": false,
            },
            "annotations": { "readOnlyHint": true },
        },
        {
            "name": "reload",
            "description": "Re-read a module's file after an edit, everywhere the session uses it. The value is the list of names it no longer provides. If the new source fails, nothing changes.",
            "inputSchema": {
                "type": "object",
                "properties": {
                    "module": { "type": "string", "description": "The name it was required under." },
                    "session": session,
                },
                "required": ["module"],
                "additionalProperties": false,
            },
        },
    ])
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    match args.iter().map(String::as_str).collect::<Vec<_>>()[..] {
        [] => {}
        ["version" | "--version" | "-V"] => {
            println!("{VERSION}");
            return Ok(());
        }
        ["help" | "--help" | "-h"] => {
            println!("{USAGE}");
            return Ok(());
        }
        _ => {
            eprintln!("{USAGE}");
            std::process::exit(2);
        }
    }
    let server = Rc::new(Server::default());
    tokio::task::LocalSet::new()
        .run_until(async move {
            let mut lines = BufReader::new(tokio::io::stdin()).lines();
            let mut running = tokio::task::JoinSet::new();
            while let Some(line) = lines.next_line().await? {
                if line.trim().is_empty() {
                    continue;
                }
                let server = server.clone();
                running.spawn_local(async move {
                    if let Some(answer) = server.answer(&line).await {
                        reply(&answer);
                    }
                });
                while running.try_join_next().is_some() {}
            }
            // The client is done asking: answer what it asked, then end, or at once if
            // nobody is left to read the answers.
            let answered = async { while running.join_next().await.is_some() {} };
            tokio::select! {
                _ = answered => {}
                _ = client_gone() => {}
            }
            Ok(())
        })
        .await
}

/// One message, one line. A client that has gone away ends its input too.
fn reply(message: &Value) {
    let mut stdout = std::io::stdout().lock();
    let _ = writeln!(stdout, "{message}").and_then(|()| stdout.flush());
}

/// Return once nothing reads our stdout: the client crashed, or was killed.
async fn client_gone() {
    loop {
        let mut stdout = libc::pollfd {
            fd: libc::STDOUT_FILENO,
            // Also asked for because macOS reports a hangup only along with an event.
            events: libc::POLLOUT,
            revents: 0,
        };
        // SAFETY: one pollfd, which outlives the call; it returns at once.
        let ready = unsafe { libc::poll(&mut stdout, 1, 0) };
        if ready > 0 && stdout.revents & (libc::POLLERR | libc::POLLHUP | libc::POLLNVAL) != 0 {
            return;
        }
        tokio::time::sleep(Duration::from_millis(200)).await;
    }
}

/// How long a daemon may take to start, and to say that it is there.
const ANSWER_LIMIT: Duration = Duration::from_secs(60);

/// How long a daemon may take to go down before it is killed.
const DOWN_LIMIT: Duration = Duration::from_secs(10);

/// The project's daemon, our child.
struct Daemon {
    child: Child,
    /// Nothing is written here. The daemon ends when this closes, which the system does
    /// however this program ends.
    life: ChildStdin,
    dir: String,
    port: u16,
    log: String,
}

impl Daemon {
    async fn start(dir: &str) -> Result<Self> {
        let program = theater_repl();
        let mut child = Command::new(&program)
            .args(["serve", "--owned"])
            .current_dir(dir)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .with_context(|| format!("running {}", program.display()))?;
        // If this returns early, `life` closes and the daemon goes down.
        let life = child.stdin.take().context("the daemon has no stdin")?;
        let stdout = child.stdout.take().context("the daemon has no stdout")?;
        let line = timeout(ANSWER_LIMIT, BufReader::new(stdout).lines().next_line())
            .await
            .context("the project's daemon did not start in time")??;
        let Some(line) = line else {
            let status = child.wait().await?;
            bail!(
                "the project's daemon did not start ({status}): is {} as new as theater-repl-mcp \
                 ({VERSION})?",
                program.display()
            );
        };
        let said: Value = serde_json::from_str(&line)
            .with_context(|| format!("the daemon gave no JSON: {line}"))?;
        if let Some(error) = said["error"].as_str() {
            bail!("the project's daemon did not start: {error}");
        }
        Ok(Self {
            child,
            life,
            dir: dir.to_string(),
            port: said["port"]
                .as_u64()
                .and_then(|port| port.try_into().ok())
                .context("the daemon gave no port")?,
            log: said["log"].as_str().unwrap_or("").to_string(),
        })
    }

    /// Whether it still runs. One that is going down closes the connection unanswered.
    async fn answers(&mut self) -> Result<bool> {
        if self.child.try_wait()?.is_some() {
            return Ok(false);
        }
        let request = transport::request(self.port, json!({ "op": "project" }));
        let answer = timeout(ANSWER_LIMIT, request).await.with_context(|| {
            format!(
                "the project's daemon doesn't answer on port {} (log: {})",
                self.port, self.log
            )
        })?;
        Ok(matches!(answer, Ok((true, dir)) if dir == self.dir))
    }

    /// Wait until it is gone, and its port free.
    async fn end(mut self) -> Result<()> {
        drop(self.life);
        if timeout(DOWN_LIMIT, self.child.wait()).await.is_err() {
            self.child.kill().await?;
        }
        Ok(())
    }
}

/// The daemon and session a call means.
struct Project {
    /// None when a port was given outright.
    dir: Option<String>,
    port: u16,
    /// The log of the daemon, when it is ours.
    log: Option<String>,
    session: Option<String>,
}

/// A session as a call uses it.
struct Session {
    id: String,
    /// What to call it in the answer.
    name: String,
    /// It was made for this call, so nothing is defined in it.
    made: bool,
}

/// How a tool failed: what `error` holds in its answer.
struct Failure {
    error: Value,
    session: Option<Session>,
}

impl<E: Into<anyhow::Error>> From<E> for Failure {
    fn from(error: E) -> Self {
        let message = format!("{:#}", error.into());
        Self {
            error: json!({ "message": message.strip_prefix("error: ").unwrap_or(&message) }),
            session: None,
        }
    }
}

#[derive(Default)]
struct Server {
    /// Held while a session evaluates for us, by the name the calls give it.
    turns: RefCell<HashMap<Option<String>, Arc<Mutex<()>>>>,
    /// The project's daemon, once a call has needed it.
    daemon: Mutex<Option<Daemon>>,
}

impl Server {
    /// Which daemon and session this folder means. Unless a port was given outright, the
    /// daemon is ours, and runs once this returns.
    async fn project(&self) -> Result<Project> {
        let mut project = project().await?;
        let Some(dir) = &project.dir else {
            return Ok(project);
        };
        let mut ours = self.daemon.lock().await;
        let running = match ours.as_mut() {
            Some(daemon) => daemon.dir == *dir && daemon.answers().await?,
            None => false,
        };
        if !running {
            if let Some(old) = ours.take() {
                old.end().await?;
            }
            *ours = Some(Daemon::start(dir).await?);
        }
        if let Some(daemon) = ours.as_ref() {
            project.port = daemon.port;
            project.log = Some(daemon.log.clone());
        }
        Ok(project)
    }

    /// The answer to one line of input; None for a notification.
    async fn answer(&self, line: &str) -> Option<Value> {
        let error = |id: Value, code: i32, message: String| {
            Some(
                json!({ "jsonrpc": "2.0", "id": id, "error": { "code": code, "message": message } }),
            )
        };
        let request: Value = match serde_json::from_str(line) {
            Ok(request) => request,
            Err(why) => return error(Value::Null, -32700, format!("not JSON: {why}")),
        };
        let Some(method) = request["method"].as_str() else {
            // An answer, though this server asks nothing, needs no answer itself.
            if request.get("result").is_some() || request.get("error").is_some() {
                return None;
            }
            return error(Value::Null, -32600, "not a JSON-RPC request".into());
        };
        let id = request.get("id")?.clone();
        let params = &request["params"];
        let result = match method {
            "initialize" => {
                let asked = params["protocolVersion"].as_str().unwrap_or("");
                let version = PROTOCOLS.iter().find(|v| **v == asked);
                json!({
                    "protocolVersion": version.unwrap_or(&PROTOCOLS[0]),
                    "capabilities": { "tools": {} },
                    "serverInfo": { "name": "theater-repl", "version": VERSION },
                    "instructions": INSTRUCTIONS,
                })
            }
            "ping" => json!({}),
            "tools/list" => json!({ "tools": tools() }),
            "tools/call" => {
                let name = params["name"].as_str().unwrap_or("");
                let tools = tools();
                let Some(tool) = tools
                    .as_array()
                    .and_then(|all| all.iter().find(|tool| tool["name"] == name))
                else {
                    return error(id, -32602, format!("no such tool: {name}"));
                };
                let answer = match check_arguments(tool, &params["arguments"]) {
                    Ok(arguments) => self.call(name, &arguments).await,
                    Err(why) => Err(why.into()),
                };
                tool_result(answer)
            }
            _ => return error(id, -32601, format!("no such method: {method}")),
        };
        Some(json!({ "jsonrpc": "2.0", "id": id, "result": result }))
    }

    async fn call(
        &self,
        tool: &str,
        arguments: &HashMap<String, String>,
    ) -> Result<Value, Failure> {
        let given = arguments.get("session").cloned();
        match tool {
            "eval" => self.eval(given, &arguments["code"]).await,
            "reload" => {
                let module = &arguments["module"];
                if module.is_empty()
                    || module.contains(|c: char| c.is_whitespace() || "()[]'`,\";#".contains(c))
                {
                    return Err(anyhow::anyhow!("{module:?} isn't a module's name").into());
                }
                let mut answer = self.eval(given, &format!("(reload {module})")).await;
                // A position in the form above isn't one in anything the caller wrote.
                if let Err(failure) = &mut answer
                    && failure.error.get("file").is_none()
                    && let Some(error) = failure.error.as_object_mut()
                {
                    error.remove("line");
                    error.remove("column");
                }
                answer
            }
            "help" => {
                let name = arguments.get("name").map(String::as_str);
                let module = arguments.get("module").map(String::as_str);
                self.help(given, name, module).await
            }
            "sessions" => sessions(&self.project().await?).await,
            "inspect" => {
                let project = self.project().await?;
                let session = find_session(&project, given).await?;
                let request = json!({ "op": "inspect", "id": session.id });
                let (ok, report) = ask(&project, request).await?;
                if !ok {
                    return Err(anyhow::anyhow!(report).into());
                }
                Ok(json!({ "report": report }))
            }
            _ => Err(anyhow::anyhow!("no such tool: {tool}").into()),
        }
    }

    async fn eval(&self, given: Option<String>, code: &str) -> Result<Value, Failure> {
        let turn = self
            .turns
            .borrow_mut()
            .entry(given.clone())
            .or_default()
            .clone();
        // The lock is fair, and tasks first run in the order they were spawned.
        let _turn = turn.lock().await;
        let project = self.project().await?;
        let session = find_session(&project, given).await?;
        let request = json!({ "op": "eval", "id": session.id, "form": code, "data": true });
        let answer = transport::ask(project.port, request).await?;
        let text = answer["text"].as_str().unwrap_or("");
        let data = &answer["data"];
        if answer["ok"] == true {
            // A daemon older than this program answers with text alone.
            let mut value = match data.as_object() {
                Some(data) => data.clone(),
                None => Map::from_iter([("value".to_string(), json!(text))]),
            };
            session.describe(&mut value);
            return Ok(value.into());
        }
        let mut failure = match data.get("error") {
            Some(error) => Failure {
                error: error.clone(),
                session: None,
            },
            None => anyhow::anyhow!("{text}").into(),
        };
        failure.session = Some(session);
        Err(failure)
    }

    async fn help(
        &self,
        given: Option<String>,
        name: Option<&str>,
        module: Option<&str>,
    ) -> Result<Value, Failure> {
        let topic = name.unwrap_or("signatures");
        let quoted = topic.replace('\\', "\\\\").replace('"', "\\\"");
        let answer = self.eval(given, &format!("(help \"{quoted}\")")).await?;
        let text = answer["value"].as_str().unwrap_or("");
        if let Some(name) = name {
            if text.starts_with("no such help topic") {
                return Err(anyhow::anyhow!("nothing here is called {name}").into());
            }
            return Ok(signature(text).unwrap_or_else(|| json!({ "name": name, "text": text })));
        }
        let names: Vec<Value> = text
            .lines()
            .filter_map(signature)
            .filter(|found| {
                let provider = found["module"].as_str().unwrap_or("");
                module.is_none_or(|wanted| {
                    provider == wanted || provider.rsplit('/').next() == Some(wanted)
                })
            })
            .map(|found| {
                json!({
                    "name": found["name"],
                    "module": found["module"],
                    "signature": found["signature"],
                })
            })
            .collect();
        if names.is_empty() {
            let of = module
                .map(|m| format!(" of a module {m}"))
                .unwrap_or_default();
            return Err(anyhow::anyhow!("the catalog has no names{of}").into());
        }
        Ok(json!({ "names": names }))
    }
}

impl Session {
    fn describe(&self, answer: &mut Map<String, Value>) {
        answer.insert("session".into(), json!(self.name));
        if self.made {
            answer.insert("new_session".into(), json!(true));
        }
    }
}

/// A `tools/call` result. The text is the structured content again, for clients that show
/// only text.
fn tool_result(answer: Result<Value, Failure>) -> Value {
    let (value, failed) = match answer {
        Ok(value) => (value, false),
        Err(failure) => {
            let mut value = Map::from_iter([("error".to_string(), failure.error)]);
            if let Some(session) = failure.session {
                session.describe(&mut value);
            }
            (Value::Object(value), true)
        }
    };
    json!({
        "content": [{ "type": "text", "text": value.to_string() }],
        "structuredContent": value,
        "isError": failed,
    })
}

/// The arguments a tool's schema allows, all strings: the ones it requires are there, and
/// one it doesn't have is an error, since dropping it would hide a slip.
fn check_arguments(tool: &Value, given: &Value) -> Result<HashMap<String, String>> {
    let schema = &tool["inputSchema"];
    let mut arguments = HashMap::new();
    for (name, value) in given.as_object().into_iter().flatten() {
        if schema["properties"].get(name).is_none() {
            let takes: Vec<&String> = schema["properties"]
                .as_object()
                .into_iter()
                .flat_map(Map::keys)
                .collect();
            bail!("{} takes no argument {name}, only {takes:?}", tool["name"]);
        }
        match value {
            Value::Null => {}
            Value::String(text) => {
                arguments.insert(name.clone(), text.clone());
            }
            _ => bail!("{name} must be a string"),
        }
    }
    for name in schema["required"].as_array().into_iter().flatten() {
        let name = name.as_str().unwrap_or("");
        if !arguments.contains_key(name) {
            bail!("{} needs the argument {name}", tool["name"]);
        }
    }
    Ok(arguments)
}

/// The `theater-repl` installed beside this program, else the one on the PATH.
fn theater_repl() -> PathBuf {
    std::env::current_exe()
        .ok()
        .and_then(|exe| Some(exe.parent()?.join("theater-repl")))
        .filter(|beside| beside.is_file())
        .unwrap_or_else(|| "theater-repl".into())
}

/// What `theater-repl project` says this folder means, whether or not a daemon runs.
async fn project() -> Result<Project> {
    let program = theater_repl();
    let out = Command::new(&program)
        .arg("project")
        .stdin(Stdio::null())
        .output()
        .await
        .with_context(|| format!("running {}", program.display()))?;
    let said = String::from_utf8_lossy(&out.stderr);
    if !out.status.success() {
        bail!("{}", said.trim().trim_start_matches("Error: "));
    }
    let answer: Value = serde_json::from_slice(&out.stdout)
        .with_context(|| format!("{} project gave no JSON", program.display()))?;
    Ok(Project {
        dir: answer["dir"].as_str().map(String::from),
        port: answer["port"]
            .as_u64()
            .and_then(|port| port.try_into().ok())
            .context("theater-repl project gave no port")?,
        log: None,
        session: answer["session"].as_str().map(String::from),
    })
}

async fn ask(project: &Project, request: Value) -> Result<(bool, String)> {
    transport::request(project.port, request).await
}

/// The session a call means: the one it names, else the project's, made if it isn't there.
/// Only that one is made, so a mistyped name is an error.
async fn find_session(project: &Project, given: Option<String>) -> Result<Session> {
    let name = match (given, &project.session) {
        (Some(given), own) if own.as_ref() != Some(&given) => {
            return Ok(Session {
                id: given.clone(),
                name: given,
                made: false,
            });
        }
        (_, Some(own)) => own.clone(),
        (_, None) => bail!(
            "which session? $THEATER_REPL_PORT names the daemon, so there is no default: name \
             a session"
        ),
    };
    let request = json!({ "op": "session", "name": name, "reuse": true });
    let (ok, answer) = ask(project, request).await?;
    match answer.split_once(' ') {
        Some((id, state @ ("made" | "running"))) if ok => Ok(Session {
            id: id.to_string(),
            name,
            made: state == "made",
        }),
        _ => bail!("{answer}"),
    }
}

async fn sessions(project: &Project) -> Result<Value, Failure> {
    let answer = transport::ask(project.port, json!({ "op": "list", "data": true })).await?;
    let text = answer["text"].as_str().unwrap_or("");
    if answer["ok"] != true {
        return Err(anyhow::anyhow!("{text}").into());
    }
    let mut out = json!({
        "project": project.dir,
        "port": project.port,
        "default": project.session,
    });
    if let Some(log) = &project.log {
        out["log"] = json!(log);
    }
    // An older daemon gives only its table.
    match answer.get("data") {
        Some(sessions) => out["sessions"] = sessions.clone(),
        None => out["text"] = json!(text),
    }
    Ok(out)
}

/// A line of `(help "NAME")` (wisp/interpreter/signatures.wisp) as data, or None when it is
/// other text:
///
///   MODULE (NAME (ARG TYPE) [(ARG TYPE)] (ARG TYPE)...) -> RESULT
///   MODULE NAME : TYPE
fn signature(line: &str) -> Option<Value> {
    if line.contains('\n') {
        return None;
    }
    let (module, signature) = line.split_once(' ')?;
    let Some(call) = signature.strip_prefix('(') else {
        let (name, ty) = signature.split_once(" : ")?;
        return (!name.contains(' '))
            .then(|| json!({ "name": name, "module": module, "type": ty }));
    };
    // The parenthesis that closes the call; those of the arguments are inside it.
    let mut depth = 1;
    let end = call.char_indices().find_map(|(at, c)| {
        depth += match c {
            '(' => 1,
            ')' => -1,
            _ => 0,
        };
        (depth == 0).then_some(at)
    })?;
    let returns = call[end + 1..].strip_prefix(" -> ")?;
    let (name, mut rest) = call[..end].split_once(' ').unwrap_or((&call[..end], ""));
    let mut arguments = Vec::new();
    while !rest.is_empty() {
        let optional = rest.starts_with('[');
        rest = rest.trim_start_matches('[').strip_prefix('(')?;
        let mut depth = 1;
        let end = rest.char_indices().find_map(|(at, c)| {
            depth += match c {
                '(' => 1,
                ')' => -1,
                _ => 0,
            };
            (depth == 0).then_some(at)
        })?;
        let (argument, ty) = rest[..end].split_once(' ')?;
        let mut described = json!({ "name": argument, "type": ty });
        rest = rest[end + 1..].trim_start_matches(']');
        if optional {
            described["optional"] = json!(true);
        }
        if let Some(after) = rest.strip_prefix("...") {
            described["repeated"] = json!(true);
            rest = after;
        }
        rest = rest.trim_start();
        arguments.push(described);
    }
    Some(json!({
        "name": name,
        "module": module,
        "signature": signature,
        "arguments": arguments,
        "returns": returns,
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn signatures_are_data() {
        let found = signature("m (f (g fn<s32 -> s32>) [(x (or s32 string))] (y any)...) -> unit");
        assert_eq!(
            found.unwrap(),
            json!({
                "name": "f",
                "module": "m",
                "signature": "(f (g fn<s32 -> s32>) [(x (or s32 string))] (y any)...) -> unit",
                "arguments": [
                    { "name": "g", "type": "fn<s32 -> s32>" },
                    { "name": "x", "type": "(or s32 string)", "optional": true },
                    { "name": "y", "type": "any", "repeated": true },
                ],
                "returns": "unit",
            })
        );
        assert_eq!(
            signature("wisp (vector->list (v vector)) -> list").unwrap()["name"],
            "vector->list"
        );
        assert_eq!(signature("m (f) -> s32").unwrap()["arguments"], json!([]));
        assert_eq!(
            signature("main n : s32").unwrap(),
            json!({ "name": "n", "module": "main", "type": "s32" })
        );
        for text in [
            "",
            "TCP: works both ways",
            "map: it is in the library",
            "a\nb : c",
        ] {
            assert!(signature(text).is_none(), "{text}");
        }
    }
}
