//! A project folder (one with a `.theater-repl.toml`) carries the daemon's port, its
//! filesystem root and the default session, and its daemon starts itself. Driven
//! through the real `theater-repl` binary, with no variables set.

use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::time::{Duration, Instant};

const BIN: &str = env!("CARGO_BIN_EXE_theater-repl");
const FILE: &str = ".theater-repl.toml";

/// A project folder with this file. Its daemon is brought down when dropped.
struct Project {
    home: PathBuf,
    dir: PathBuf,
}

impl Project {
    fn new(name: &str, file: &str) -> Self {
        let home = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("target/project-test")
            .join(format!("{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&home);
        std::fs::create_dir_all(home.join("app/src/deep")).unwrap();
        let home = std::fs::canonicalize(home).unwrap();
        let dir = home.join("app");
        std::fs::write(dir.join(FILE), file).unwrap();
        Self { home, dir }
    }

    fn command(&self, dir: &Path, args: &[&str]) -> Command {
        let mut command = Command::new(BIN);
        command
            .args(args)
            .current_dir(dir)
            .env("HOME", &self.home)
            .env_remove("XDG_STATE_HOME")
            .env_remove("THEATER_REPL_PORT")
            .stdin(Stdio::null());
        command
    }

    fn cli(&self, args: &[&str]) -> Output {
        self.command(&self.dir, args).output().unwrap()
    }

    fn ok(&self, args: &[&str]) -> String {
        ok(self.cli(args))
    }

    fn fails(&self, args: &[&str]) -> String {
        fails(self.cli(args))
    }

    fn piped(&self, args: &[&str], input: &str) -> Output {
        let mut child = self
            .command(&self.dir, args)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        child
            .stdin
            .take()
            .unwrap()
            .write_all(input.as_bytes())
            .unwrap();
        child.wait_with_output().unwrap()
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = self.cli(&["down"]);
    }
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).trim().to_string()
}

fn ok(out: Output) -> String {
    assert!(out.status.success(), "{}", text(&out.stderr));
    text(&out.stdout)
}

fn fails(out: Output) -> String {
    assert!(
        !out.status.success(),
        "should fail, gave {}",
        text(&out.stdout)
    );
    text(&out.stderr)
}

fn free_port() -> u16 {
    std::net::TcpListener::bind("127.0.0.1:0")
        .unwrap()
        .local_addr()
        .unwrap()
        .port()
}

/// The ticket's goal: `cd project && theater-repl eval - <<'LISP'`, and nothing else.
#[test]
fn an_empty_project_file_is_enough_to_evaluate() {
    let project = Project::new("goal", "");
    let first = project.piped(&["eval", "-"], "(define n 41)\n(+ n 1)\n");
    let said = text(&first.stderr);
    assert_eq!(ok(first), "42");
    assert!(
        said.contains("started this project's daemon") && said.contains("new session main"),
        "{said}"
    );

    // The same daemon and session from a folder below, with nothing more to say.
    let below = project.dir.join("src/deep");
    let out = project
        .command(&below, &["eval", "(+ n 2)"])
        .output()
        .unwrap();
    assert_eq!(text(&out.stderr), "");
    assert_eq!(ok(out), "43");
    // no arguments: stdin; and the project's session by its name
    assert_eq!(ok(project.piped(&["eval"], "(+ n 3)")), "44");
    assert_eq!(project.ok(&["eval", "main", "n"]), "41");

    // The filesystem root is the project folder.
    std::fs::write(
        project.dir.join("hi.wisp"),
        "(module hi (provide hi) (define hi 7))",
    )
    .unwrap();
    project.ok(&["eval", "(require hi \"hi.wisp\")"]);
    assert_eq!(project.ok(&["eval", "(+ hi 0)"]), "7");

    // The other verbs that take a session use the project's too.
    assert!(project.ok(&["cursors"]).starts_with("NAME"));
    assert!(project.ok(&["chain-tail"]).contains("hi.wisp"));
    assert_eq!(project.ok(&["read"]), "");
    let status = project.ok(&["status"]);
    assert!(
        status.contains(&format!("project: {}", project.dir.display())),
        "{status}"
    );

    // `down` stops it and doesn't start one; the next command does.
    project.ok(&["down"]);
    let gone = loop {
        let out = project.cli(&["down"]);
        if !out.status.success() {
            break text(&out.stderr);
        }
    };
    assert!(gone.contains("no theater-repl daemon"), "{gone}");
    assert!(project.fails(&["eval", "n"]).contains("no such session: n"));
    assert!(
        project
            .fails(&["eval", "(+ n 1)"])
            .contains("unbound symbol: n")
    );
}

#[test]
fn the_file_names_the_port_the_root_and_the_session() {
    let port = free_port();
    let project = Project::new(
        "names",
        &format!("port = {port}\nsession = \"dev\"\n[filesystem]\nroot = \"src\"\n"),
    );
    std::fs::write(
        project.dir.join("src/x.wisp"),
        "(module x (provide x) (define x 5))",
    )
    .unwrap();
    project.ok(&["eval", "(require x \"x.wisp\")"]);
    // the same session, reached as before from outside any project
    let at = port.to_string();
    let out = project
        .command(&project.home, &["-p", &at, "eval", "dev", "(+ x 1)"])
        .output()
        .unwrap();
    assert_eq!(ok(out), "6");
}

#[test]
fn new_is_safe_to_repeat() {
    let project = Project::new("new", "");
    // At once, on a daemon that isn't running: one daemon, one session.
    let racing: Vec<_> = (0..4)
        .map(|_| {
            project
                .command(&project.dir, &["new", "work"])
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .unwrap()
        })
        .collect();
    let ids: Vec<String> = racing
        .into_iter()
        .map(|child| ok(child.wait_with_output().unwrap()))
        .collect();
    assert!(ids.iter().all(|id| *id == ids[0]), "{ids:?}");

    project.ok(&["eval", "work", "(define kept 1)"]);
    assert_eq!(project.ok(&["new", "work"]), ids[0]);
    assert_eq!(project.ok(&["eval", "work", "(+ kept 0)"]), "1");
    // Asking for another actor under that name isn't the same request.
    let manifest = Path::new(env!("CARGO_MANIFEST_DIR")).join("../manifest.toml");
    assert!(
        project
            .fails(&["new", "work", "--manifest", manifest.to_str().unwrap()])
            .contains("already runs another actor")
    );
    // A session nobody made is an error, not a new session.
    assert!(
        project
            .fails(&["eval", "wrok", "1"])
            .contains("no such session: wrok")
    );
}

/// A command reaches its own project's daemon or none.
#[test]
fn another_daemon_on_the_port_is_refused() {
    let port = free_port();
    let file = format!("port = {port}\n");
    let one = Project::new("one", &file);
    let two = Project::new("two", &file);
    one.ok(&["eval", "(define here 1)"]);
    for args in [&["eval", "(+ here 0)"][..], &["down"], &["list"]] {
        let error = two.fails(args);
        assert!(
            error.contains(&format!("the daemon of {}", one.dir.display())),
            "{error}"
        );
    }
    assert_eq!(one.ok(&["eval", "(+ here 0)"]), "1");
}

#[test]
fn a_port_given_outright_skips_the_project() {
    let port = free_port().to_string();
    let project = Project::new("outright", "");
    // nothing there, and nothing started
    let error = project.fails(&["-p", &port, "list"]);
    assert!(error.contains("no theater-repl daemon"), "{error}");
    let out = project
        .command(&project.dir, &["list"])
        .env("THEATER_REPL_PORT", &port)
        .output()
        .unwrap();
    let error = fails(out);
    assert!(
        error.contains("from $THEATER_REPL_PORT, not the project's")
            && error.contains(&format!("no theater-repl daemon on 127.0.0.1:{port}")),
        "{error}"
    );
    // outside a project, eval without a session is a usage error, as it was
    let out = project
        .command(&project.home, &["eval"])
        .env("THEATER_REPL_PORT", &port)
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2));
}

#[test]
fn a_daemon_that_cannot_start_says_why() {
    let bad = "[[service]]\nname = \"web\"\nstart = \"/abs.wisp\"\n";
    let project = Project::new("bad", bad);
    let error = project.fails(&["eval", "1"]);
    assert!(
        error.contains("did not start") && error.contains("must be a path under"),
        "{error}"
    );
    std::fs::write(project.dir.join(FILE), "prot = 1\n").unwrap();
    assert!(project.fails(&["list"]).contains("unknown field `prot`"));
}

/// The project's session can be a service: the command waits for its start instead of
/// taking its name with a plain session.
#[test]
fn the_default_session_can_be_a_service() {
    let project = Project::new(
        "service",
        "session = \"web\"\n[[service]]\nname = \"web\"\nstart = \"web.wisp\"\n",
    );
    std::fs::write(project.dir.join("web.wisp"), "(define served 9)").unwrap();
    assert_eq!(project.ok(&["eval", "(+ served 0)"]), "9");
    project.ok(&["stop", "web"]);
    assert!(
        project
            .fails(&["eval", "(+ served 0)"])
            .contains("service web is stopped")
    );
}

/// ntwk-tickets' own packages (see the fixture's README), set out in a project as the
/// README's "Running an app" says.
fn tickets_app(project: &Project) {
    let packages = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/tickets-app");
    let build = project.dir.join("build");
    std::fs::create_dir_all(&build).unwrap();
    for name in ["tickets-app.wasm", "tickets-core.wasm", "ntwk-node.wasm"] {
        std::fs::copy(packages.join(name), build.join(name)).unwrap();
    }
    std::fs::copy(
        packages.join("ntwk-node.toml"),
        project.dir.join("ntwk-node.toml"),
    )
    .unwrap();
    std::fs::create_dir_all(project.dir.join("home/node")).unwrap();
    let manifest = r#"
name = "tickets-app"
version = "0.1.0"
package = "tickets-app"
[permission_policy.runtime]
type = "restrict"
config = { children = true, built_in_only = true }
[[handler]]
type = "self"
[[handler]]
type = "rpc"
[[handler]]
type = "message-server"
[[handler]]
type = "random"
[[handler]]
type = "lifecycle"
[[handler]]
type = "runtime"
[[handler]]
type = "filesystem"
path = "DIR/home"
[[handler]]
type = "keys"
keys = ["ntwk-me", "ntwk-node-*"]
[[handler]]
type = "tcp"
allowed_listen = ["127.0.0.1:0"]
"#
    .replace("DIR", &project.dir.display().to_string());
    std::fs::write(project.dir.join("tickets.toml"), manifest).unwrap();
}

/// An app of several packages runs in a project as a keeper runs it: its root's
/// manifest, and the ones its root spawns, name packages, and `[packages]` says which
/// files those are.
#[test]
fn packages_named_in_the_file_run_an_app() {
    let project = Project::new(
        "packages",
        "[keys]\ndir = \"keys\"\n[packages]\n\
         tickets-app = \"build/tickets-app.wasm\"\n\
         tickets-core = \"build/tickets-core.wasm\"\n\
         ntwk-node = \"build/ntwk-node.wasm\"\n",
    );
    std::fs::create_dir_all(project.dir.join("keys")).unwrap();
    tickets_app(&project);
    let dir = project.dir.display();
    let form = format!(
        r#"(define its (lambda (r) (match r ((ok v) v))))
(define app (its (spawn-actor "{dir}/tickets.toml")))
(define set-up (call app "ntwk:tickets/app.setup" "{dir}/home" "127.0.0.1:0"
  (its (fs-read-text "ntwk-node.toml"))))
set-up"#
    );
    let set_up = ok(project.piped(&["eval", "-"], &form));
    assert!(set_up.starts_with("(ok "), "{set_up}");

    project.ok(&["eval", "(define core (its set-up))"]);
    let tickets = "(call core \"ntwk:tickets/core.tickets\")";
    assert_eq!(project.ok(&["eval", tickets]), "(ok #<list ticket ()>)");

    let form = r#"(define p (its (call core "ntwk:tickets/core.start" "demo" (list-new string))))
(call core "ntwk:tickets/core.open" p "Fix it" "It's broken." "" false)"#;
    let opened = ok(project.piped(&["eval", "-"], form));
    assert!(opened.starts_with("(ok "), "{opened}");
    // the core hears of its own events from its node, a moment later
    let deadline = Instant::now() + Duration::from_secs(20);
    loop {
        let listed = project.ok(&["eval", tickets]);
        if listed.contains("\"Fix it\"") {
            break;
        }
        assert!(Instant::now() < deadline, "{listed}");
        std::thread::sleep(Duration::from_millis(100));
    }
}

/// The daemon's own spawns read the names too: `new --manifest`, and a service.
#[test]
fn a_session_and_a_service_can_name_a_package() {
    let project = Project::new(
        "named",
        "[packages]\nmine = \"mine.wasm\"\n\
         [[service]]\nname = \"web\"\nstart = \"web.wisp\"\nmanifest = \"mine.toml\"\n",
    );
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    std::fs::copy(actor.join("actor.wasm"), project.dir.join("mine.wasm")).unwrap();
    let manifest = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let package = (manifest.lines())
        .find(|line| line.starts_with("package"))
        .unwrap();
    std::fs::write(
        project.dir.join("mine.toml"),
        manifest.replace(package, "package = \"mine\""),
    )
    .unwrap();
    std::fs::write(project.dir.join("web.wisp"), "(define served 9)").unwrap();

    project.ok(&["new", "work", "--manifest", "mine.toml"]);
    assert_eq!(project.ok(&["eval", "work", "(+ 1 2)"]), "3");
    let deadline = Instant::now() + Duration::from_secs(20);
    while !project.cli(&["eval", "web", "served"]).status.success() {
        let services = project.ok(&["services"]);
        assert!(Instant::now() < deadline, "{services}");
        std::thread::sleep(Duration::from_millis(100));
    }
    assert!(project.ok(&["list"]).contains("mine.wasm"));
}

#[test]
fn a_package_that_cannot_be_named_stops_the_daemon() {
    let project = Project::new("unbuilt", "[packages]\ncore = \"build/core.wasm\"\n");
    let error = project.fails(&["eval", "1"]);
    let path = project.dir.join("build/core.wasm");
    assert!(
        error.contains("did not start")
            && error.contains(&format!("[packages] core: reading {}", path.display())),
        "{error}"
    );
    std::fs::write(
        project.dir.join(FILE),
        "[packages]\nbuilt-in = \"other.wasm\"\n",
    )
    .unwrap();
    let error = project.fails(&["eval", "1"]);
    assert!(error.contains("the daemon's own interpreter"), "{error}");
}
