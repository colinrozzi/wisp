//! A folder carries the daemon's port, its filesystem root and the default session, with
//! or without a `.theater-repl.toml` to set them. Here a terminal runs the daemon
//! (`theater-repl serve`); mcp.rs has the one an MCP server runs. Driven through the real
//! `theater-repl` binary, with no variables set.

use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::time::{Duration, Instant};

const BIN: &str = env!("CARGO_BIN_EXE_theater-repl");
const FILE: &str = ".theater-repl.toml";

/// A project folder with this file, and its daemon once it is served.
struct Project {
    home: PathBuf,
    dir: PathBuf,
    daemon: Option<Running>,
}

/// Killed when dropped, so a failing test leaves nothing running.
struct Running(std::process::Child);

impl Drop for Running {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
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
        Self {
            home,
            dir,
            daemon: None,
        }
    }

    /// A project with its daemon running, as in a terminal of its own.
    fn served(name: &str, file: &str) -> Self {
        let mut project = Self::new(name, file);
        project.serve();
        project
    }

    fn serve(&mut self) {
        let log = std::fs::File::create(self.log()).unwrap();
        let child = self
            .command(&self.dir, &["serve"])
            .stderr(log)
            .spawn()
            .unwrap();
        self.daemon = Some(Running(child));
        eventually("the daemon answers", || {
            let daemon = &mut self.daemon.as_mut().unwrap().0;
            assert!(daemon.try_wait().unwrap().is_none(), "{}", self.logged());
            self.cli(&["status"]).status.success()
        });
    }

    fn log(&self) -> PathBuf {
        self.home.join("serve.log")
    }

    fn logged(&self) -> String {
        std::fs::read_to_string(self.log()).unwrap()
    }

    /// The daemon's exit, which is on its way.
    fn ended(&mut self) -> std::process::ExitStatus {
        let mut daemon = self.daemon.take().unwrap();
        let mut status = None;
        eventually("the daemon exits", || {
            status = daemon.0.try_wait().unwrap();
            status.is_some()
        });
        status.unwrap()
    }

    fn command(&self, dir: &Path, args: &[&str]) -> Command {
        let mut command = Command::new(BIN);
        command
            .args(args)
            .current_dir(dir)
            .env("HOME", &self.home)
            .env_remove("XDG_STATE_HOME")
            .env_remove("XDG_DATA_HOME")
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

/// `cd project && theater-repl eval - <<'LISP'`: no port, session or variable to give.
#[test]
fn an_empty_project_file_is_enough_to_evaluate() {
    let mut project = Project::served("goal", "");
    let first = project.piped(&["eval", "-"], "(define n 41)\n(+ n 1)\n");
    let said = text(&first.stderr);
    assert_eq!(ok(first), "42");
    assert!(said.contains("new session main"), "{said}");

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

    // `down` stops it. The next daemon starts empty.
    project.ok(&["down"]);
    assert!(project.ended().success());
    assert!(project.fails(&["down"]).contains("no theater-repl daemon"));
    project.serve();
    assert!(project.fails(&["eval", "n"]).contains("no such session: n"));
    assert!(
        project
            .fails(&["eval", "(+ n 1)"])
            .contains("unbound symbol: n")
    );
}

/// With no file at all (ticket t-967ce8), the current folder is the project.
#[test]
fn a_folder_needs_no_file() {
    let mut project = Project::new("plain", "");
    std::fs::remove_file(project.dir.join(FILE)).unwrap();
    project.serve();
    project.ok(&["eval", "(fs-write \"out.txt\" \"hi\")"]);
    assert!(project.dir.join("out.txt").is_file());
    let here: serde_json::Value = serde_json::from_str(&project.ok(&["project"])).unwrap();
    assert_eq!(here["dir"], project.dir.to_str().unwrap());
    assert_eq!(here["session"], "main");

    // Nothing says that a folder below belongs to it; a file would.
    let below = project.dir.join("src");
    let error = fails(project.command(&below, &["list"]).output().unwrap());
    for part in ["app/src", FILE, "-p PORT"] {
        assert!(error.contains(part), "doesn't say {part}: {error}");
    }

    std::fs::remove_dir_all(&project.dir).unwrap();
    assert!(project.ended().success());
    let gone = format!("{} is gone", project.dir.display());
    assert!(project.logged().contains(&gone), "{}", project.logged());
}

/// A project's file is all of its daemon's config, and the user's isn't added to it.
#[test]
fn a_project_file_replaces_the_users_config() {
    let mut project = Project::new("replaces", "");
    let config = project.home.join(".config/theater-repl");
    std::fs::create_dir_all(&config).unwrap();
    std::fs::write(config.join("config.toml"), "[keys]\ndir = \"/k\"\n").unwrap();
    project.serve();
    let answer = project.ok(&["eval", "(key-list)"]);
    assert!(answer.contains("no key directory configured"), "{answer}");
}

/// A daemon belongs to who started it, and a command that ends at once can own none
/// (ticket t-8b5473): it says how to get one, and starts nothing.
#[test]
fn a_command_starts_no_daemon() {
    let port = free_port();
    let project = Project::new("none", &format!("port = {port}\n"));
    for args in [
        &["eval", "(+ 1 2)"][..],
        &["read"],
        &["inspect"],
        &["list"],
        &["new", "x"],
    ] {
        let error = project.fails(args);
        for part in [
            "no theater-repl daemon is running",
            project.dir.to_str().unwrap(),
            "theater-repl serve",
            "theater-repl-mcp",
        ] {
            assert!(error.contains(part), "{args:?} doesn't say {part}: {error}");
        }
        assert!(!listening(port), "{args:?} started a daemon");
    }
    // Which one a command would mean needs none running.
    let here: serde_json::Value = serde_json::from_str(&project.ok(&["project"])).unwrap();
    assert_eq!(here["port"], port);
    assert_eq!(here["dir"], project.dir.to_str().unwrap());
    assert_eq!(here["session"], "main");
    assert!(!listening(port));
}

#[test]
fn the_file_names_the_port_the_root_and_the_session() {
    let port = free_port();
    let project = Project::served(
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
    let project = Project::served("new", "");
    // At once: one session.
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
    let one = Project::served("one", &file);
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
    // and it has no default session, so eval without one is a usage error
    let out = project
        .command(&project.home, &["eval"])
        .env("THEATER_REPL_PORT", &port)
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2));
}

#[test]
fn a_bad_project_file_says_why() {
    let bad = "[[service]]\nname = \"web\"\nstart = \"/abs.wisp\"\n";
    let project = Project::new("bad", bad);
    let error = project.fails(&["serve"]);
    assert!(error.contains("must be a path under"), "{error}");
    std::fs::write(project.dir.join(FILE), "prot = 1\n").unwrap();
    for args in [["serve"], ["list"]] {
        assert!(project.fails(&args).contains("unknown field `prot`"));
    }
}

/// The project's session can be a service: the command waits for its start instead of
/// taking its name with a plain session.
#[test]
fn the_default_session_can_be_a_service() {
    let mut project = Project::new(
        "service",
        "session = \"web\"\n[[service]]\nname = \"web\"\nstart = \"web.wisp\"\n",
    );
    std::fs::write(project.dir.join("web.wisp"), "(define served 9)").unwrap();
    project.serve();
    assert_eq!(project.ok(&["eval", "(+ served 0)"]), "9");
    project.ok(&["stop", "web"]);
    assert!(
        project
            .fails(&["eval", "(+ served 0)"])
            .contains("service web is stopped")
    );
}

fn listening(port: u16) -> bool {
    std::net::TcpStream::connect(("127.0.0.1", port)).is_ok()
}

/// Long enough for a daemon to notice that its project is gone, and to stop.
const NOTICE: Duration = Duration::from_secs(60);

fn eventually(what: &str, mut done: impl FnMut() -> bool) {
    let deadline = Instant::now() + NOTICE;
    while !done() {
        assert!(Instant::now() < deadline, "not in {NOTICE:?}: {what}");
        std::thread::sleep(Duration::from_millis(100));
    }
}

/// An agent's worktree is removed when it is done, with nothing left in it to run
/// `down` from (ticket t-bf961c). A busy session doesn't keep the daemon either.
#[test]
fn a_daemon_stops_when_its_folder_is_deleted() {
    let port = free_port();
    let mut project = Project::served("deleted", &format!("port = {port}\n"));
    project.ok(&["eval", "(define spin (lambda (n) (spin (+ n 1))))"]);
    let mut busy = project
        .command(&project.dir, &["eval", "(spin 0)"])
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .unwrap();
    std::thread::sleep(Duration::from_millis(500));
    assert!(listening(port));

    std::fs::remove_dir_all(&project.dir).unwrap();
    assert!(project.ended().success());
    eventually("the busy eval ends", || busy.try_wait().unwrap().is_some());
    let file = project.dir.join(FILE);
    let log = project.logged();
    assert!(
        log.contains(&format!("{} is gone", file.display())),
        "{log}"
    );
}

/// The file makes the folder a project, so it is enough that the file goes. A daemon
/// named by its port is nobody's project, and stays.
#[test]
fn only_a_projects_daemon_stops_without_the_file() {
    let (port, plain_port) = (free_port(), free_port());
    let project = Project::new("unmade", &format!("port = {port}\n"));
    let serve = |args: &[&str]| {
        let mut command = project.command(&project.dir, args);
        Running(command.stderr(Stdio::null()).spawn().unwrap())
    };
    let mut plain = serve(&["-p", &plain_port.to_string(), "serve"]);
    let mut own = serve(&["serve"]);
    eventually("both listen", || listening(port) && listening(plain_port));

    std::fs::remove_file(project.dir.join(FILE)).unwrap();
    let mut status = None;
    eventually("the project's daemon exits", || {
        status = own.0.try_wait().unwrap();
        status.is_some()
    });
    assert!(status.unwrap().success(), "{status:?}");
    assert!(
        plain.0.try_wait().unwrap().is_none() && listening(plain_port),
        "a plain daemon stopped too"
    );
}
