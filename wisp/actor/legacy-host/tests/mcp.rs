//! `theater-repl-mcp`: the MCP server an agent talks to instead of a shell. Driven as a
//! client drives it, over its stdin and stdout, in a project folder and with no variables.

use serde_json::{Value, json};
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};

const REPL: &str = env!("CARGO_BIN_EXE_theater-repl");
const MCP: &str = env!("CARGO_BIN_EXE_theater-repl-mcp");

/// An MCP server running in `dir`, a project unless `file` is None.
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
        .env_remove("THEATER_REPL_PORT")
        .stdin(Stdio::null());
    command
}

impl Server {
    fn new(name: &str, file: Option<&str>) -> Self {
        Self::with(name, file, &[])
    }

    fn with(name: &str, file: Option<&str>, variables: &[(&str, &str)]) -> Self {
        let home = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("target/mcp-test")
            .join(format!("{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&home);
        std::fs::create_dir_all(home.join("app/src")).unwrap();
        let home = std::fs::canonicalize(home).unwrap();
        let dir = home.join("app");
        if let Some(file) = file {
            std::fs::write(dir.join(".theater-repl.toml"), file).unwrap();
        }
        // From a folder below the project's, as it is found by walking up.
        let mut child = command(MCP, &home, &dir.join("src"))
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
        self.stdin.take();
        let _ = self.child.wait();
        if self.dir.join(".theater-repl.toml").exists() {
            let _ = self.cli(&["down"]);
        }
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

/// Outside a project there's nothing to go by, and the error says how to make one.
#[test]
fn outside_a_project() {
    let port = std::net::TcpListener::bind("127.0.0.1:0")
        .unwrap()
        .local_addr()
        .unwrap()
        .port();
    let mut server = Server::with("outside", None, &[("THEATER_REPL_PORT", &port.to_string())]);
    let error = server.fails("eval", json!({ "code": "1" }));
    let message = error["message"].as_str().unwrap();
    assert!(message.contains(".theater-repl.toml"), "{message}");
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
