//! `theater-repl-mcp`: the MCP server an agent talks to instead of a shell. Driven as a
//! client drives it, over its stdin and stdout, in a folder and with no variables.

use serde_json::{Value, json};
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};
use std::time::{Duration, Instant};

const REPL: &str = env!("CARGO_BIN_EXE_theater-repl");
const MCP: &str = env!("CARGO_BIN_EXE_theater-repl-mcp");

/// An MCP server running in `dir`.
struct Server {
    home: PathBuf,
    dir: PathBuf,
    child: Child,
    stdin: Option<ChildStdin>,
    stdout: BufReader<ChildStdout>,
    next: u64,
}

fn command(program: &str, home: &Path, dir: &Path) -> Command {
    let mut command = Command::new(program);
    command
        .current_dir(dir)
        .env("HOME", home)
        .env_remove("XDG_STATE_HOME")
        .env_remove("XDG_DATA_HOME")
        .env_remove("THEATER_REPL_PORT")
        .stdin(Stdio::null());
    command
}

/// A home with a folder in it, which has this project file unless it is None.
fn home(name: &str, file: Option<&str>) -> PathBuf {
    let home = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/mcp-test")
        .join(format!("{}-{name}", std::process::id()));
    let _ = std::fs::remove_dir_all(&home);
    std::fs::create_dir_all(home.join("app/src")).unwrap();
    let home = std::fs::canonicalize(home).unwrap();
    if let Some(file) = file {
        std::fs::write(home.join("app/.theater-repl.toml"), file).unwrap();
    }
    home
}

/// The running processes: (pid, parent's pid). One that has ended and waits to be reaped
/// isn't running.
fn processes() -> Vec<(u32, u32)> {
    let out = Command::new("ps")
        .args(["-A", "-o", "pid=,ppid=,stat="])
        .output()
        .unwrap();
    String::from_utf8_lossy(&out.stdout)
        .lines()
        .filter_map(|line| {
            let mut words = line.split_whitespace();
            let pid = words.next()?.parse().ok()?;
            let parent = words.next()?.parse().ok()?;
            (!words.next()?.starts_with('Z')).then_some((pid, parent))
        })
        .collect()
}

/// The one child of the MCP server `pid`: its daemon.
fn daemon_of(pid: u32) -> u32 {
    let children: Vec<u32> = processes()
        .iter()
        .filter(|(_, parent)| *parent == pid)
        .map(|(child, _)| *child)
        .collect();
    assert_eq!(children.len(), 1, "the children of {pid}: {children:?}");
    children[0]
}

fn free_port() -> u16 {
    std::net::TcpListener::bind("127.0.0.1:0")
        .unwrap()
        .local_addr()
        .unwrap()
        .port()
}

fn eventually(what: &str, limit: Duration, mut done: impl FnMut() -> bool) {
    let started = Instant::now();
    while !done() {
        assert!(started.elapsed() < limit, "not in {limit:?}: {what}");
        std::thread::sleep(Duration::from_millis(50));
    }
}

/// The process ends within a few seconds.
fn ends(what: &str, pid: u32) {
    eventually(&format!("{what} ends"), Duration::from_secs(8), || {
        processes().iter().all(|(running, _)| *running != pid)
    });
}

impl Server {
    fn new(name: &str, file: Option<&str>) -> Self {
        Self::with(name, file, &[])
    }

    fn with(name: &str, file: Option<&str>, variables: &[(&str, &str)]) -> Self {
        let home = home(name, file);
        Self::start_in(home, variables)
    }

    /// Another client in the same folder.
    fn beside(&self) -> Self {
        Self::start_in(self.home.clone(), &[])
    }

    fn start_in(home: PathBuf, variables: &[(&str, &str)]) -> Self {
        let dir = home.join("app");
        // A project file is found from a folder below it. Without one, the folder is it.
        let from = match dir.join(".theater-repl.toml").exists() {
            true => dir.join("src"),
            false => dir.clone(),
        };
        let mut child = command(MCP, &home, &from)
            .envs(variables.iter().copied())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut server = Self {
            stdin: child.stdin.take(),
            stdout: BufReader::new(child.stdout.take().unwrap()),
            home,
            dir,
            child,
            next: 0,
        };
        let hello = server.request(
            "initialize",
            json!({ "protocolVersion": "2025-06-18", "capabilities": {},
                    "clientInfo": { "name": "test", "version": "0" } }),
        );
        assert_eq!(hello["result"]["protocolVersion"], "2025-06-18", "{hello}");
        assert_eq!(hello["result"]["serverInfo"]["name"], "theater-repl");
        assert!(hello["result"]["capabilities"]["tools"].is_object());
        server.send(&json!({ "jsonrpc": "2.0", "method": "notifications/initialized" }));
        server
    }

    fn send(&mut self, message: &Value) {
        self.send_line(&message.to_string());
    }

    fn send_line(&mut self, line: &str) {
        writeln!(self.stdin.as_mut().unwrap(), "{line}").unwrap();
    }

    fn receive(&mut self) -> Value {
        let mut line = String::new();
        self.stdout.read_line(&mut line).unwrap();
        serde_json::from_str(&line).unwrap_or_else(|e| panic!("{e}: {line:?}"))
    }

    fn start(&mut self, method: &str, params: Value) -> u64 {
        self.next += 1;
        let id = self.next;
        self.send(&json!({ "jsonrpc": "2.0", "id": id, "method": method, "params": params }));
        id
    }

    fn request(&mut self, method: &str, params: Value) -> Value {
        let id = self.start(method, params);
        let answer = self.receive();
        assert_eq!(answer["id"], id, "{answer}");
        answer
    }

    /// A tool's result: (isError, structuredContent). Its text is the same JSON, for a
    /// client that only shows text.
    fn call(&mut self, tool: &str, arguments: Value) -> (bool, Value) {
        let answer = self.request(
            "tools/call",
            json!({ "name": tool, "arguments": arguments }),
        );
        result(&answer)
    }

    fn ok(&mut self, tool: &str, arguments: Value) -> Value {
        let (failed, value) = self.call(tool, arguments);
        assert!(!failed, "{value}");
        value
    }

    fn fails(&mut self, tool: &str, arguments: Value) -> Value {
        let (failed, value) = self.call(tool, arguments);
        assert!(failed, "{value}");
        value["error"].clone()
    }

    fn write(&self, path: &str, text: &str) {
        std::fs::write(self.dir.join(path), text).unwrap();
    }

    fn cli(&self, args: &[&str]) -> std::process::Output {
        command(REPL, &self.home, &self.dir)
            .args(args)
            .output()
            .unwrap()
    }
}

fn result(answer: &Value) -> (bool, Value) {
    let result = &answer["result"];
    assert!(result.is_object(), "{answer}");
    let text = result["content"][0]["text"].as_str().unwrap();
    let value = result["structuredContent"].clone();
    assert_eq!(serde_json::from_str::<Value>(text).unwrap(), value);
    (result["isError"] == true, value)
}

impl Drop for Server {
    fn drop(&mut self) {
        // Its daemon ends with it.
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// The ticket's goal: in a project, nothing to set up and nothing to quote.
#[test]
fn eval_gives_a_value_and_its_type() {
    let mut server = Server::new("eval", Some(""));
    let first = server.ok("eval", json!({ "code": "(define n 41)\n(+ n 1)" }));
    assert_eq!(
        first,
        json!({ "value": "42", "type": "s32", "session": "main", "new_session": true })
    );
    for (code, value, ty) in [
        // the same session, and a string as its text
        (
            r#"(string-append "say \"hi\"" "\n")"#,
            "say \"hi\"\n",
            "string",
        ),
        ("(+ n 1)", "42", "s32"),
        ("(string->bytes \"a\")", "#<list u8 (#<u8 97>)>", "list<u8>"),
        ("(string->s32 \"4\")", "(some 4)", "option<s32>"),
        ("(list 1 \"a\")", "(1 \"a\")", "list"),
        ("(lambda (x) x)", "#<closure>", "function"),
        (
            "(fn inc ((x s32)) s32 (+ x 1)) inc",
            "#<function>",
            "fn<s32 -> s32>",
        ),
        (
            "(record point (x s32) (y s32)) (point 1 2)",
            "(point 1 2)",
            "point",
        ),
        ("(hash-map \"a\" 1)", "#<map ((\"a\" 1))>", "map"),
        ("(list)", "()", "unit"),
        ("(= 1.5 1.5)", "1", "s32"),
        ("'n", "n", "symbol"),
    ] {
        assert_eq!(
            server.ok("eval", json!({ "code": code })),
            json!({ "value": value, "type": ty, "session": "main" }),
            "{code}"
        );
    }
    // The CLI, in the same project, talks to the same session.
    let out = server.cli(&["eval", "(+ n 0)"]);
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), "41");
}

#[test]
fn an_error_says_where_it_happened() {
    let mut server = Server::new("errors", Some(""));
    server.ok("eval", json!({ "code": "0" }));

    // Made by a function: which one, and which form of the code called it.
    let error = server.fails(
        "eval",
        json!({ "code": "(define (boom x) (car x))\n\n  (boom 1)" }),
    );
    assert_eq!(error["function"], "boom", "{error}");
    assert_eq!(error["module"], "main");
    assert_eq!((&error["line"], &error["column"]), (&json!(3), &json!(3)));
    let message = error["message"].as_str().unwrap();
    assert!(message.starts_with("car/cdr expects a list"), "{message}");

    // At top level there is no function.
    let error = server.fails("eval", json!({ "code": "1\nnonesuch" }));
    assert_eq!(error["message"], "unbound symbol: nonesuch");
    assert_eq!((&error["line"], &error["column"]), (&json!(2), &json!(1)));
    assert_eq!(error["module"], "main");
    assert!(error.get("function").is_none(), "{error}");
    assert!(error.get("file").is_none(), "{error}");

    // Code that can't be read: where the reader stopped.
    let error = server.fails("eval", json!({ "code": "(define a 1)\n(+ a (car \"x\")" }));
    assert_eq!((&error["line"], &error["column"]), (&json!(2), &json!(1)));
    assert!(error["message"].as_str().unwrap().contains("unclosed"));

    // In a file: that file, and the position in it.
    server.write("bad.wisp", "(module bad\n  (define a ))) )\n");
    let error = server.fails("eval", json!({ "code": "1 (require bad \"bad.wisp\")" }));
    assert_eq!(error["file"], "bad.wisp", "{error}");
    assert_eq!(error["line"], 2);
    server.write(
        "trips.wisp",
        "(module trips (provide f)\n (define f (car 1)))",
    );
    let error = server.fails("eval", json!({ "code": "(require trips \"trips.wisp\")" }));
    assert_eq!(error["file"], "trips.wisp", "{error}");
    assert_eq!(error["module"], "trips");
    // the line is of the file named, and it isn't known here
    assert!(error.get("line").is_none(), "{error}");

    // A failure leaves nothing behind for the next one.
    let error = server.fails("eval", json!({ "code": "(+ 1 oops)" }));
    assert_eq!(
        error,
        json!({ "message": "unbound symbol: oops", "line": 1, "column": 1, "module": "main" })
    );
}

#[test]
fn help_is_data() {
    let mut server = Server::new("help", Some(""));
    assert_eq!(
        server.ok("help", json!({ "name": "http-req" })),
        json!({
            "name": "http-req",
            "module": "theater:simple/http-client",
            "signature": "(http-req (method string) (url string) [(headers list<list<string>>)] [(body bytes)]) -> result<http-response string>",
            "arguments": [
                { "name": "method", "type": "string" },
                { "name": "url", "type": "string" },
                { "name": "headers", "type": "list<list<string>>", "optional": true },
                { "name": "body", "type": "bytes", "optional": true },
            ],
            "returns": "result<http-response string>",
        })
    );
    let list = server.ok("help", json!({ "name": "string-append" }));
    assert_eq!(list["module"], "wisp");
    assert_eq!(
        list["arguments"],
        json!([{ "name": "text", "type": "string", "repeated": true }])
    );

    // The session's own functions, and a module's, once it has been required.
    server.ok(
        "eval",
        json!({ "code": "(fn apply2 ((f fn<s32 -> s32>) (x s32)) s32 (f (f x))) (require list \"std/list.wisp\")" }),
    );
    let own = server.ok("help", json!({ "name": "apply2" }));
    assert_eq!(own["module"], "main");
    assert_eq!(own["returns"], "s32");
    assert_eq!(own["arguments"][0]["type"], "fn<s32 -> s32>");
    let map = server.ok("help", json!({ "name": "map" }));
    assert_eq!(map["module"], "list");
    assert_eq!(map["signature"], "(map (f any) (xs any)) -> any");

    // The catalog, whole and one module of it.
    let all = server.ok("help", json!({}));
    let names = all["names"].as_array().unwrap();
    assert!(names.len() > 150, "{}", names.len());
    let files = server.ok("help", json!({ "module": "filesystem" }));
    let files = files["names"].as_array().unwrap();
    assert!(
        files
            .iter()
            .all(|v| v["module"] == "theater:simple/filesystem")
    );
    assert!(files.iter().any(|v| v["name"] == "fs-read"
        && v["signature"] == "(fs-read (path string)) -> result<list<u8> filesystem-error>"));
    assert!(names.len() > files.len());

    // Guides are text; a name nobody has is an error.
    let guide = server.ok("help", json!({ "name": "triggers" }));
    assert!(guide["text"].as_str().unwrap().contains("on-tick"));
    let error = server.fails("help", json!({ "name": "no\"such" }));
    assert!(error["message"].as_str().unwrap().contains("no\"such"));
    server.fails("help", json!({ "module": "nonesuch" }));
}

#[test]
fn sessions_inspect_and_reload() {
    let mut server = Server::new("rest", Some("session = \"dev\"\n"));
    // Nothing there yet: asking makes nothing.
    let none = server.ok("sessions", json!({}));
    assert_eq!(none["sessions"], json!([]));
    assert_eq!(none["default"], "dev");
    assert_eq!(none["project"], server.dir.to_str().unwrap());

    server.write(
        "m.wisp",
        "(module m (provide f g) (define f 1) (define g 1))",
    );
    server.ok("eval", json!({ "code": "(require m \"m.wisp\")" }));
    server.write("m.wisp", "(module m (provide f) (define f 2))");
    assert_eq!(
        server.ok("reload", json!({ "module": "m" })),
        json!({ "value": "(g)", "type": "list", "session": "dev" })
    );
    assert_eq!(
        server.ok("eval", json!({ "code": "(+ f 0)" }))["value"],
        "2"
    );
    let error = server.fails("reload", json!({ "module": "x" }));
    assert_eq!(error["message"], "module is not loaded: x");
    assert!(error.get("line").is_none(), "{error}");
    let error = server.fails("reload", json!({ "module": "m) (define f 9" }));
    assert!(
        error["message"]
            .as_str()
            .unwrap()
            .contains("a module's name")
    );
    assert_eq!(
        server.ok("eval", json!({ "code": "(+ f 0)" }))["value"],
        "2"
    );

    assert!(server.cli(&["new", "scratch"]).status.success());
    server.ok(
        "eval",
        json!({ "code": "(define only 1)", "session": "scratch" }),
    );
    server.fails("eval", json!({ "code": "only" }));
    // A name nobody made is an error, not a new session.
    let error = server.fails("eval", json!({ "code": "1", "session": "scrach" }));
    assert_eq!(error["message"], "no such session: scrach");

    let sessions = server.ok("sessions", json!({}));
    let mut names: Vec<&str> = sessions["sessions"]
        .as_array()
        .unwrap()
        .iter()
        .map(|s| {
            assert!(s["id"].as_str().unwrap().len() >= 8, "{s}");
            assert!(s["age_seconds"].is_u64(), "{s}");
            s["name"].as_str().unwrap()
        })
        .collect();
    names.sort();
    assert_eq!(names, ["dev", "scratch"]);

    let report = server.ok("inspect", json!({}));
    let report = report["report"].as_str().unwrap();
    assert!(
        report.contains("name:     dev") && report.contains("m.wisp"),
        "{report}"
    );
    let report = server.ok("inspect", json!({ "session": "scratch" }));
    assert!(
        report["report"]
            .as_str()
            .unwrap()
            .contains("name:     scratch")
    );
}

/// A daemon that went away is started again, and the answer says what that lost.
#[test]
fn a_daemon_that_stopped_is_started_again() {
    let mut server = Server::new("again", Some(""));
    server.ok("eval", json!({ "code": "(define n 1)" }));
    assert!(server.cli(&["down"]).status.success());
    let answer = server.ok("eval", json!({ "code": "2" }));
    assert_eq!(answer["new_session"], true);
}

/// A long evaluation doesn't hold up the others, and evaluations in one session happen
/// in the order they were asked for.
#[test]
fn a_busy_session_does_not_block_the_server() {
    let mut server = Server::new("busy", Some(""));
    server.ok("eval", json!({ "code": "1" }));
    assert!(server.cli(&["new", "other"]).status.success());
    server.ok(
        "eval",
        json!({ "code": "(define (spin n) (if (= n 0) 0 (spin (- n 1))))" }),
    );
    let eval = |code: &str| json!({ "name": "eval", "arguments": { "code": code } });
    let spin = server.start("tools/call", eval("(define after (spin 300000))"));
    let then = server.start("tools/call", eval("(+ after 7)"));
    let ping = server.start("ping", json!({}));
    let other = server.start(
        "tools/call",
        json!({ "name": "eval", "arguments": { "code": "5", "session": "other" } }),
    );
    let mut order = Vec::new();
    for _ in 0..4 {
        let answer = server.receive();
        let id = answer["id"].as_u64().unwrap();
        if id == then {
            assert_eq!(result(&answer).1["value"], "7");
        }
        order.push(id);
    }
    let at = |id| order.iter().position(|o| *o == id).unwrap();
    assert!(
        at(ping) < at(spin) && at(other) < at(spin) && at(spin) < at(then),
        "{order:?}"
    );
}

#[test]
fn the_protocol() {
    let mut server = Server::new("protocol", Some(""));
    let tools = server.request("tools/list", json!({}));
    let tools = tools["result"]["tools"].as_array().unwrap();
    let names: Vec<_> = tools.iter().map(|t| t["name"].as_str().unwrap()).collect();
    assert_eq!(names, ["eval", "help", "sessions", "inspect", "reload"]);
    for tool in tools {
        assert_eq!(tool["inputSchema"]["type"], "object");
        assert!(tool["description"].as_str().unwrap().len() > 20);
    }
    assert_eq!(
        server.request("nonesuch", json!({}))["error"]["code"],
        -32601
    );
    let unknown = server.request("tools/call", json!({ "name": "evil" }));
    assert_eq!(unknown["error"]["code"], -32602);
    server.send_line("{ not json");
    let bad = server.receive();
    assert_eq!(
        (&bad["error"]["code"], &bad["id"]),
        (&json!(-32700), &Value::Null)
    );

    // Wrong arguments are the caller's to fix, so they are a tool's error.
    let error = server.fails("eval", json!({ "form": "1" }));
    assert!(
        error["message"].as_str().unwrap().contains("form"),
        "{error}"
    );
    let error = server.fails("eval", json!({ "code": 1 }));
    assert!(
        error["message"].as_str().unwrap().contains("code"),
        "{error}"
    );

    // A version it doesn't know gets the newest one it does.
    let hello = server.request("initialize", json!({ "protocolVersion": "1999-01-01" }));
    assert_eq!(hello["result"]["protocolVersion"], "2025-11-25");

    // The end of its input ends it, once what was asked is answered.
    let last = server.start(
        "tools/call",
        json!({ "name": "eval", "arguments": { "code": "3" } }),
    );
    server.stdin.take();
    let answer = server.receive();
    assert_eq!(answer["id"], last);
    assert_eq!(result(&answer).1["value"], "3");
    assert!(server.child.wait().unwrap().success());
}

/// No project file (ticket t-967ce8): the folder it runs in is the agent's working
/// directory, with a daemon and a default session of its own.
#[test]
fn a_folder_with_no_project_file() {
    let mut server = Server::new("plain", None);
    assert_eq!(
        server.ok("eval", json!({ "code": "(define n 41) (+ n 1)" })),
        json!({ "value": "42", "type": "s32", "session": "main", "new_session": true })
    );
    let daemon = daemon_of(server.child.id());

    // Sessions read and write the folder.
    server.write("lib.wisp", "(module lib (provide seven) (define seven 7))");
    let code = "(require lib \"lib.wisp\") (fs-write \"out.txt\" \"hi\") (+ seven 0)";
    assert_eq!(server.ok("eval", json!({ "code": code }))["value"], "7");
    let written = std::fs::read_to_string(server.dir.join("out.txt")).unwrap();
    assert_eq!(written, "hi");

    let sessions = server.ok("sessions", json!({}));
    assert_eq!(sessions["project"], server.dir.to_str().unwrap());
    assert_eq!(sessions["default"], "main");

    // The CLI in the folder reaches the same session.
    let out = server.cli(&["eval", "(+ n 0)"]);
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), "41");

    // Keys work with nothing configured, and are kept outside the folder.
    let made = server.ok("eval", json!({ "code": "(key-new \"k\")" }));
    assert!(
        made["value"].as_str().unwrap().starts_with("(ok "),
        "{made}"
    );
    let keys = server.home.join(".local/share/theater-repl/keys");
    assert!(keys.join("k.key").is_file());

    assert!(!server.dir.join(".theater-repl.toml").exists());
    server.stdin.take();
    ends("the daemon", daemon);
}

/// The user's config is where settings live without a project file. What it says about one
/// daemon (its root and its services) isn't every folder's.
#[test]
fn a_folder_with_no_project_file_has_the_users_settings() {
    let home = home("user", None);
    let config = home.join(".config/theater-repl");
    std::fs::create_dir_all(&config).unwrap();
    std::fs::create_dir_all(home.join("elsewhere")).unwrap();
    std::fs::write(home.join("elsewhere/web.wisp"), "1").unwrap();
    std::fs::write(
        config.join("config.toml"),
        "[keys]\ndir = \"my-keys\"\n[http]\nallowed_hosts = [\"127.0.0.1\"]\n\
         [filesystem]\nroot = \"~/elsewhere\"\n\
         [[service]]\nname = \"web\"\nstart = \"web.wisp\"\n",
    )
    .unwrap();
    let mut server = Server::start_in(home, &[]);

    server.ok("eval", json!({ "code": "(key-new \"k\")" }));
    assert!(config.join("my-keys/k.key").is_file());

    let mut get = |url: &str| {
        let answer = server.ok("eval", json!({ "code": format!("(http-get \"{url}\")") }));
        answer["value"].as_str().unwrap().to_string()
    };
    let allowed = get(&format!("http://127.0.0.1:{}/", free_port()));
    assert!(!allowed.contains("not in allowed_hosts"), "{allowed}");
    let other = get("http://example.com/");
    assert!(other.contains("not in allowed_hosts"), "{other}");

    server.ok("eval", json!({ "code": "(fs-write \"out.txt\" \"hi\")" }));
    assert!(server.dir.join("out.txt").is_file());
    let sessions = server.ok("sessions", json!({}));
    assert_eq!(
        sessions["sessions"].as_array().unwrap().len(),
        1,
        "{sessions}"
    );
    let log = std::fs::read_to_string(sessions["log"].as_str().unwrap()).unwrap();
    assert!(log.contains("[filesystem], [[service]]"), "{log}");
}

/// A port given outright is some other program's daemon: none is started, and it has no
/// default session.
#[test]
fn a_port_given_outright() {
    let port = free_port();
    let mut server = Server::with(
        "outright",
        None,
        &[("THEATER_REPL_PORT", &port.to_string())],
    );
    let error = server.fails("eval", json!({ "code": "1" }));
    let message = error["message"].as_str().unwrap();
    assert!(message.contains("name a session"), "{message}");
    let error = server.fails("sessions", json!({}));
    let message = error["message"].as_str().unwrap();
    assert!(
        message.contains(&format!("no theater-repl daemon on 127.0.0.1:{port}")),
        "{message}"
    );
}

/// A project whose daemon can't start: the tool says why, and the server goes on.
#[test]
fn a_daemon_that_cannot_start_says_why() {
    let mut server = Server::new("cannot", Some("prot = 1\n"));
    let error = server.fails("eval", json!({ "code": "1" }));
    assert!(
        error["message"]
            .as_str()
            .unwrap()
            .contains("unknown field `prot`"),
        "{error}"
    );
    server.write(".theater-repl.toml", "");
    assert_eq!(server.ok("eval", json!({ "code": "1" }))["value"], "1");
}

const SPIN: &str = "(define (spin n) (if (= n 0) 0 (spin (- n 1))))";

/// The daemon is the MCP server's child, and ends with it (ticket t-8b5473).
#[test]
fn the_daemon_ends_when_the_input_does() {
    let mut server = Server::new("closes", Some(""));
    server.ok("eval", json!({ "code": "1" }));
    let daemon = daemon_of(server.child.id());
    server.stdin.take();
    ends("the server", server.child.id());
    ends("the daemon", daemon);
    assert!(server.child.wait().unwrap().success());
}

#[test]
fn the_daemon_ends_when_the_server_is_killed() {
    let mut server = Server::new("killed", Some(""));
    server.ok("eval", json!({ "code": SPIN }));
    let daemon = daemon_of(server.child.id());
    // A busy session doesn't keep it.
    server.start(
        "tools/call",
        json!({ "name": "eval", "arguments": { "code": "(spin 100000000)" } }),
    );
    std::thread::sleep(Duration::from_millis(500));
    server.child.kill().unwrap();
    server.child.wait().unwrap();
    ends("the daemon", daemon);
}

/// The client, with no chance to say goodbye, while the server works for it. This one is
/// a process of its own: this test binary, running only `a_client_that_waits`.
#[test]
fn both_end_when_the_client_crashes() {
    let home = home("crash", Some(""));
    let mut client = Command::new(std::env::current_exe().unwrap())
        .args(["--exact", "a_client_that_waits", "--ignored", "--nocapture"])
        .env("MCP_TEST_HOME", &home)
        .stdout(Stdio::null())
        .spawn()
        .unwrap();
    let busy = home.join("busy");
    eventually("the client is busy", Duration::from_secs(120), || {
        busy.exists()
    });
    let pids = std::fs::read_to_string(&busy).unwrap();
    let (server, daemon) = pids.split_once(' ').unwrap();
    client.kill().unwrap();
    client.wait().unwrap();
    ends("the server", server.parse().unwrap());
    ends("the daemon", daemon.parse().unwrap());
}

#[test]
#[ignore = "the client that both_end_when_the_client_crashes kills"]
fn a_client_that_waits() {
    let Some(home) = std::env::var_os("MCP_TEST_HOME") else {
        return;
    };
    let mut server = Server::start_in(home.into(), &[]);
    server.ok("eval", json!({ "code": SPIN }));
    let pids = format!("{} {}", server.child.id(), daemon_of(server.child.id()));
    server.start(
        "tools/call",
        json!({ "name": "eval", "arguments": { "code": "(spin 100000000)" } }),
    );
    std::thread::sleep(Duration::from_millis(500));
    // Whole when it is there.
    std::fs::write(server.home.join("pids"), pids).unwrap();
    std::fs::rename(server.home.join("pids"), server.home.join("busy")).unwrap();
    std::thread::sleep(Duration::from_secs(120));
}

/// Two clients in one folder: each its own daemon, port, log and sessions.
#[test]
fn two_servers_in_one_folder_are_apart() {
    let mut one = Server::new("two", Some(&format!("[inspect]\nport = {}\n", free_port())));
    one.ok("eval", json!({ "code": "(define mine 1)" }));
    let mut two = one.beside();
    assert_eq!(
        two.ok("eval", json!({ "code": "(define mine 2)" }))["new_session"],
        true
    );
    for (server, mine) in [(&mut one, "1"), (&mut two, "2")] {
        assert_eq!(
            server.ok("eval", json!({ "code": "(+ mine 0)" }))["value"],
            mine
        );
    }
    let (at_one, at_two) = (one.ok("sessions", json!({})), two.ok("sessions", json!({})));
    assert_ne!(at_one["port"], at_two["port"]);
    for at in [&at_one, &at_two] {
        assert_eq!(at["sessions"].as_array().unwrap().len(), 1);
        let log = std::fs::read_to_string(at["log"].as_str().unwrap()).unwrap();
        let port = format!("daemon on 127.0.0.1:{}", at["port"]);
        assert_eq!(log.matches("daemon on").count(), 1, "{log}");
        assert!(log.contains(&port), "{log}");
    }

    // The first has the project's port, where the CLI looks. The other's is named.
    let at = |port: &Value, args: &[&str]| {
        let port = port.to_string();
        let mut all = vec!["-p", &port];
        all.extend(args);
        let out = one.cli(&all);
        String::from_utf8_lossy(&out.stdout).trim().to_string()
    };
    let out = one.cli(&["eval", "(+ mine 0)"]);
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), "1");
    assert_eq!(at(&at_two["port"], &["eval", "main", "(+ mine 0)"]), "2");

    // One ends, with its daemon, and the other is as it was.
    let daemon = daemon_of(one.child.id());
    drop(one);
    ends("the first daemon", daemon);
    assert_eq!(
        two.ok("eval", json!({ "code": "(+ mine 0)" }))["value"],
        "2"
    );
}

/// The daemon in a terminal is the terminal's: a client starts its own beside it.
#[test]
fn a_daemon_in_a_terminal_is_left_alone() {
    let home = home("terminal", Some(""));
    let dir = home.join("app");
    let mut serve = command(REPL, &home, &dir)
        .arg("serve")
        .stderr(Stdio::null())
        .spawn()
        .unwrap();
    eventually("serve answers", Duration::from_secs(60), || {
        let list = command(REPL, &home, &dir).arg("list").output().unwrap();
        list.status.success()
    });
    let mut server = Server::start_in(home, &[]);
    server.ok("eval", json!({ "code": "(define n 1)" }));
    let out = server.cli(&["eval", "(+ n 0)"]);
    assert!(!out.status.success(), "the terminal's daemon has n");
    drop(server);
    let running = serve.try_wait().unwrap().is_none();
    serve.kill().unwrap();
    serve.wait().unwrap();
    assert!(running, "the terminal's daemon ended with the server");
}
