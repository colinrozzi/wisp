//! The boot list (`[[service]]` in the config), driven through the real
//! `theater-repl` binary: `serve` starts each service, a killed one comes back
//! under its name, a crash-looping one gives up at its limit, and one stopped
//! on purpose stays stopped until `start`.

use std::path::Path;
use std::process::{Child, Command, Output};
use std::time::{Duration, Instant};

const BIN: &str = env!("CARGO_BIN_EXE_theater-repl");

/// A daemon on a free port with a boot list, brought down when dropped.
struct Daemon {
    child: Child,
    port: u16,
}

impl Daemon {
    /// Serve with a filesystem root holding `files`, and `services` (TOML
    /// `[[service]]` tables) as the boot list.
    fn start(test: &str, files: &[(&str, &str)], services: &str) -> Self {
        let root = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("target/services-test")
            .join(format!("{}-{test}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        let fs = root.join("fs");
        std::fs::create_dir_all(&fs).unwrap();
        for (name, text) in files {
            let path = fs.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        let config = root.join("config.toml");
        std::fs::write(
            &config,
            format!(
                "[filesystem]\nroot = {:?}\n\n{services}",
                fs.display().to_string()
            ),
        )
        .unwrap();
        let port = std::net::TcpListener::bind("127.0.0.1:0")
            .unwrap()
            .local_addr()
            .unwrap()
            .port();
        let child = Command::new(BIN)
            .args(["-p", &port.to_string(), "--config"])
            .arg(&config)
            .arg("serve")
            .current_dir(&root)
            .stdout(std::process::Stdio::null())
            .stderr(std::fs::File::create(root.join("daemon.log")).unwrap())
            .spawn()
            .unwrap();
        let daemon = Self { child, port };
        let deadline = Instant::now() + Duration::from_secs(60);
        while !daemon.cli(&["status"]).status.success() {
            assert!(Instant::now() < deadline, "daemon did not come up");
            std::thread::sleep(Duration::from_millis(200));
        }
        daemon
    }

    fn cli(&self, args: &[&str]) -> Output {
        Command::new(BIN)
            .args(["-p", &self.port.to_string()])
            .args(args)
            .output()
            .unwrap()
    }

    fn ok(&self, args: &[&str]) -> String {
        let out = self.cli(args);
        assert!(out.status.success(), "{args:?}: {}", text(&out.stderr));
        text(&out.stdout)
    }

    /// The `services` row for `name`, split into words: NAME STATE RESTARTS ID
    /// LAST-DEATH... ("given up" is two words).
    fn service(&self, name: &str) -> Vec<String> {
        let table = self.ok(&["services"]);
        let row = table
            .lines()
            .find(|line| line.split_whitespace().next() == Some(name))
            .unwrap_or_else(|| panic!("no service {name} in:\n{table}"));
        row.replace("given up", "given-up")
            .split_whitespace()
            .map(String::from)
            .collect()
    }

    /// Wait until service `name` satisfies `done`; its row then.
    fn until(&self, name: &str, what: &str, done: impl Fn(&[String]) -> bool) -> Vec<String> {
        let deadline = Instant::now() + Duration::from_secs(90);
        loop {
            let row = self.service(name);
            if done(&row) {
                return row;
            }
            assert!(Instant::now() < deadline, "{name} never {what}: {row:?}");
            std::thread::sleep(Duration::from_millis(250));
        }
    }

    /// The ACTOR of the session named `name` in `list`, if there is one.
    fn actor(&self, name: &str) -> Option<String> {
        self.ok(&["list"])
            .lines()
            .map(|line| line.split_whitespace().collect::<Vec<_>>())
            .find(|words| words.get(1) == Some(&name))
            .map(|words| words[3].to_string())
    }
}

impl Drop for Daemon {
    fn drop(&mut self) {
        let _ = self.cli(&["down"]);
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).trim().to_string()
}

const GOOD: &str = "(define booted 42)\n(define started (list 1 2))\n";

#[test]
fn boot_starts_services_and_a_killed_one_comes_back() {
    let daemon = Daemon::start(
        "kill",
        &[("svc/start.wisp", GOOD)],
        "[[service]]\nname = \"svc\"\nstart = \"svc/start.wisp\"\n",
    );
    let first = daemon.until("svc", "ran", |row| row[1] == "running");
    assert_eq!(first[2], "0");
    assert_eq!(daemon.ok(&["eval", "svc", "booted"]), "42");
    assert!(daemon.ok(&["status"]).contains("services:"));
    let old = daemon.actor("svc").unwrap();

    // Killed from another session: a fresh session under the same name runs
    // the start file again.
    daemon.ok(&["new", "killer"]);
    daemon.ok(&["eval", "killer", &format!("(kill-actor \"{old}\")")]);
    let row = daemon.until("svc", "restarted", |row| {
        row[1] == "running" && row[2] == "1"
    });
    assert_eq!(row[4], "killed", "{row:?}");
    let new = daemon.actor("svc").unwrap();
    assert_ne!(new, old);
    assert_eq!(daemon.ok(&["eval", "svc", "booted"]), "42");
    // The killed session is not listed beside it.
    let list = daemon.ok(&["list"]);
    assert!(!list.contains(&old), "{list}");
}

#[test]
fn a_crash_looping_service_gives_up_at_its_limit() {
    let daemon = Daemon::start(
        "loop",
        &[
            ("bad.wisp", "(define x 1)\n(no-such-verb)\n"),
            ("ok.wisp", GOOD),
        ],
        "[[service]]\nname = \"bad\"\nstart = \"bad.wisp\"\nmax_restarts = 1\n\n\
         [[service]]\nname = \"fine\"\nstart = \"ok.wisp\"\n",
    );
    let row = daemon.until("bad", "gave up", |row| row[1] == "given-up");
    assert_eq!(row[2], "1", "one restart, then the limit: {row:?}");
    let death = row[4..].join(" ");
    assert!(
        death.contains("start file failed") && death.contains("no-such-verb"),
        "{death}"
    );
    assert!(daemon.ok(&["status"]).contains("given up"));
    assert_eq!(daemon.actor("bad"), None);
    // The other service is not affected.
    assert_eq!(daemon.service("fine")[1], "running");
    std::thread::sleep(Duration::from_secs(2));
    assert_eq!(daemon.service("bad")[1], "given-up");
}

#[test]
fn a_stopped_service_stays_stopped_until_started() {
    let daemon = Daemon::start(
        "stop",
        &[("ok.wisp", GOOD)],
        "[[service]]\nname = \"svc\"\nstart = \"ok.wisp\"\n",
    );
    daemon.until("svc", "ran", |row| row[1] == "running");
    daemon.ok(&["stop", "svc"]);
    std::thread::sleep(Duration::from_secs(3));
    let row = daemon.service("svc");
    assert_eq!((row[1].as_str(), row[2].as_str()), ("stopped", "0"));
    assert_eq!(daemon.actor("svc"), None);

    daemon.ok(&["start", "svc"]);
    daemon.until("svc", "started again", |row| row[1] == "running");
    assert_eq!(daemon.ok(&["eval", "svc", "booted"]), "42");
    assert!(!daemon.cli(&["start", "svc"]).status.success());
    assert!(!daemon.cli(&["start", "nobody"]).status.success());
}

/// A service with `manifest = PATH` starts from that manifest instead of the
/// daemon's default actor (0156: the root supervisor needs a store base_path
/// that its children's lie inside). Here the manifest narrows tcp to no
/// listening, which the default doesn't: the same start file listens in one
/// service and is refused in the other, and status names the manifest.
/// `package = "built-in"`: a service's own manifest runs the daemon's built-in
/// interpreter, with no wasm file beside it to keep in step with upgrades, and
/// its blocks still narrow it (0156).
#[test]
fn a_manifest_can_name_the_built_in_interpreter() {
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let manifest = std::fs::read_to_string(actor.join("manifest.toml"))
        .unwrap()
        .replace("package = \"./actor.wasm\"", "package = \"built-in\"")
        + "\n[[handler]]\ntype = \"tcp\"\nallowed_listen = []\nallowed_connect = []\n";
    assert!(manifest.contains("package = \"built-in\""));
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-manifest-built-in", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("narrow.toml");
    std::fs::write(&path, manifest).unwrap();

    let daemon = Daemon::start(
        "built-in",
        &[("svc/start.wisp", GOOD)],
        &format!(
            "[[service]]\nname = \"narrow\"\nstart = \"svc/start.wisp\"\nmanifest = {:?}\n",
            path.display().to_string()
        ),
    );
    daemon.until("narrow", "ran", |row| row[1] == "running");
    assert_eq!(daemon.ok(&["eval", "narrow", "booted"]), "42");
    let listened = daemon.ok(&["eval", "narrow", "(tcp-listen \"127.0.0.1:0\")"]);
    assert!(listened.contains("not allowed"), "{listened}");
}

/// A child an actor spawns can name the built-in interpreter too (theater #263,
/// registered by the daemon): its manifest says `package = "built-in"`, with no
/// file of that name anywhere, and it runs the daemon's own interpreter. Its
/// blocks still narrow it, as a file package's would: its start file's
/// tcp-listen is refused, and it writes what it got where the test reads it.
#[test]
fn a_spawned_child_can_name_the_built_in_interpreter() {
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let fs = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-spawn-built-in", std::process::id()))
        .join("fs");
    let child = std::fs::read_to_string(actor.join("manifest.toml"))
        .unwrap()
        .replace("package = \"./actor.wasm\"", "package = \"built-in\"")
        + &format!(
            "\n[[handler]]\ntype = \"filesystem\"\npath = {:?}\n\n\
             [[handler]]\ntype = \"tcp\"\nallowed_listen = []\nallowed_connect = []\n",
            fs.display().to_string()
        );
    assert!(child.contains("package = \"built-in\""));
    // the parent names its start file and itself as the one it reports to, then
    // spawns it (a start file must report, wisp #143)
    let parent = format!(
        "(msg-register)\n(define on-message (lambda (e) (bytes->string (car e))))\n\
         (define base (match (fs-read-text \"child-base.toml\") ((ok t) t) ((err e) \"\")))\n\
         (fs-write \"child.toml\" (string-append \"initial_state = '''start child.wisp\nreport \" (self) \"'''\n\" base))\n\
         (define kid (spawn-actor {:?}))\n",
        fs.join("child.toml").display().to_string()
    );
    let daemon = Daemon::start(
        "spawn-built-in",
        &[
            ("child-base.toml", &child),
            (
                "child.wisp",
                "(fs-write \"child-out\" (match (tcp-listen \"127.0.0.1:0\") ((ok l) \"listened\") ((err e) e)))\n",
            ),
            ("svc/start.wisp", &parent),
        ],
        "[[service]]\nname = \"parent\"\nstart = \"svc/start.wisp\"\n",
    );
    daemon.until("parent", "ran", |row| row[1] == "running");
    assert!(!fs.join("built-in").exists() && !fs.parent().unwrap().join("built-in").exists());
    let kid = daemon.ok(&["eval", "parent", "kid"]);
    assert!(kid.starts_with("(ok"), "spawn-actor: {kid}");
    let out = fs.join("child-out");
    let deadline = Instant::now() + Duration::from_secs(30);
    while !out.exists() {
        assert!(
            Instant::now() < deadline,
            "the child never ran its start file: {kid}"
        );
        std::thread::sleep(Duration::from_millis(200));
    }
    let got = std::fs::read_to_string(&out).unwrap();
    assert!(got.contains("not allowed"), "the child's tcp-listen: {got}");
}

#[test]
fn a_service_can_start_from_its_own_manifest() {
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let package = std::fs::canonicalize(actor.join("actor.wasm")).unwrap();
    let manifest = std::fs::read_to_string(actor.join("manifest.toml"))
        .unwrap()
        .replace(
            "package = \"./actor.wasm\"",
            &format!("package = \"{}\"", package.display()),
        )
        + "\n[[handler]]\ntype = \"tcp\"\nallowed_listen = []\nallowed_connect = []\n";
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-manifest-file", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("narrow.toml");
    std::fs::write(&path, manifest).unwrap();

    let daemon = Daemon::start(
        "manifest",
        &[("svc/start.wisp", GOOD)],
        &format!(
            "[[service]]\nname = \"plain\"\nstart = \"svc/start.wisp\"\n\n\
             [[service]]\nname = \"narrow\"\nstart = \"svc/start.wisp\"\nmanifest = {:?}\n",
            path.display().to_string()
        ),
    );
    daemon.until("plain", "ran", |row| row[1] == "running");
    daemon.until("narrow", "ran", |row| row[1] == "running");
    // both ran the start file
    assert_eq!(daemon.ok(&["eval", "narrow", "booted"]), "42");
    assert!(
        daemon
            .ok(&["status", "narrow"])
            .contains(&path.display().to_string())
    );
    assert!(
        !daemon
            .ok(&["status", "plain"])
            .contains(&path.display().to_string())
    );
    // the default listens; the manifest's tcp block refuses it
    let listen = |name: &str| {
        let port = std::net::TcpListener::bind("127.0.0.1:0")
            .unwrap()
            .local_addr()
            .unwrap()
            .port();
        daemon.ok(&["eval", name, &format!("(tcp-listen \"127.0.0.1:{port}\")")])
    };
    assert!(listen("plain").starts_with("(ok"), "{}", listen("plain"));
    assert!(
        listen("narrow").contains("not allowed"),
        "{}",
        listen("narrow")
    );
}

/// A manifest the daemon could rewrite is refused at start (lux, 0156): here it
/// is group- and world-writable, so the service never starts, and its last
/// death says why. (The test's config is the test user's own, so a manifest the
/// same user owns is fine, as above; on server3 config.toml is root's, and then
/// a manifest the daemon's user owns is refused as well.)
#[test]
fn a_manifest_the_daemon_could_rewrite_is_refused() {
    use std::os::unix::fs::PermissionsExt;
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let package = std::fs::canonicalize(actor.join("actor.wasm")).unwrap();
    let manifest = std::fs::read_to_string(actor.join("manifest.toml"))
        .unwrap()
        .replace(
            "package = \"./actor.wasm\"",
            &format!("package = \"{}\"", package.display()),
        );
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-manifest-loose", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("loose.toml");
    std::fs::write(&path, manifest).unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o666)).unwrap();

    let daemon = Daemon::start(
        "loose",
        &[("svc/start.wisp", GOOD)],
        &format!(
            "[[service]]\nname = \"loose\"\nstart = \"svc/start.wisp\"\nmanifest = {:?}\n",
            path.display().to_string()
        ),
    );
    let row = daemon.until("loose", "was refused", |row| {
        row[1] != "starting" && row.len() > 4
    });
    assert_ne!(row[1], "running", "{row:?}");
    let last = row[4..].join(" ");
    assert!(last.contains("world-writable"), "{last}");
}

/// A service with `roster = PATH` gets that file's lines as `service-roster`,
/// a vector of strings defined before its start file runs, with quotes,
/// backslashes and tabs intact (0156: the supervisor's roster, checked by the
/// daemon like a manifest instead of read from the fs root). A world-writable
/// roster fails the start, and says why.
#[test]
fn a_service_gets_its_roster_before_its_start_file() {
    use std::os::unix::fs::PermissionsExt;
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-roster-file", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let roster = dir.join("roster");
    std::fs::write(&roster, "service web\nsays \"hi\" \\ there\tok\n").unwrap();
    let loose = dir.join("loose");
    std::fs::write(&loose, "service web\n").unwrap();
    std::fs::set_permissions(&loose, std::fs::Permissions::from_mode(0o666)).unwrap();

    // the start file uses the roster, so it must exist by then
    let start = "(define lines (vector-length service-roster))\n";
    let daemon = Daemon::start(
        "roster",
        &[("svc/start.wisp", start)],
        &format!(
            "[[service]]\nname = \"rostered\"\nstart = \"svc/start.wisp\"\nroster = {:?}\n\n\
             [[service]]\nname = \"loose\"\nstart = \"svc/start.wisp\"\nroster = {:?}\n",
            roster.display().to_string(),
            loose.display().to_string()
        ),
    );
    daemon.until("rostered", "ran", |row| row[1] == "running");
    assert_eq!(daemon.ok(&["eval", "rostered", "lines"]), "2");
    assert_eq!(
        daemon.ok(&["eval", "rostered", "(vector-ref service-roster 1)"]),
        "says \"hi\" \\ there\tok"
    );
    let row = daemon.until("loose", "was refused", |row| {
        row[1] != "starting" && row.len() > 4
    });
    assert_ne!(row[1], "running", "{row:?}");
    assert!(row[4..].join(" ").contains("world-writable"), "{row:?}");
}

/// A request between two service actors (0277): the answering service's
/// on-request answers it; one with no on-request answers an error and keeps
/// running (0279).
#[test]
fn a_service_answers_another_services_request() {
    let answering = "(msg-register)\n(define on-request (lambda (e) (string-append \"echo \" (bytes->string (list-get e 1)))))\n";
    let silent = "(msg-register)\n";
    let asking = "(define booted 1)\n";
    let daemon = Daemon::start(
        "request",
        &[
            ("ans/start.wisp", answering),
            ("sil/start.wisp", silent),
            ("ask/start.wisp", asking),
        ],
        "[[service]]\nname = \"ans\"\nstart = \"ans/start.wisp\"\n\n\
         [[service]]\nname = \"sil\"\nstart = \"sil/start.wisp\"\n\n\
         [[service]]\nname = \"ask\"\nstart = \"ask/start.wisp\"\n",
    );
    for name in ["ans", "sil", "ask"] {
        daemon.until(name, "running", |row| row[1] == "running");
    }
    let ans = daemon.actor("ans").unwrap();
    let sil = daemon.actor("sil").unwrap();
    let ask = |to: &str| {
        daemon.ok(&[
            "eval",
            "ask",
            &format!("(match (msg-request \"{to}\" \"ping\") ((ok b) (bytes->string b)) ((err e) (string-append \"err \" e)))"),
        ])
    };
    assert_eq!(ask(&ans), "echo ping");
    assert_eq!(ask(&sil), "err no on-request handler");
    // the one without on-request is still the same running actor
    assert_eq!(daemon.actor("sil").unwrap(), sil);
    assert_eq!(daemon.ok(&["eval", "sil", "(+ 1 2)"]), "3");
}

/// A service that calls (panic reason) stops, and the boot list records why
/// before it starts it again (0279).
#[test]
fn a_service_that_panics_is_recorded_as_panicked() {
    let daemon = Daemon::start(
        "panic",
        &[("svc/start.wisp", GOOD)],
        "[[service]]\nname = \"svc\"\nstart = \"svc/start.wisp\"\n",
    );
    daemon.until("svc", "ran", |row| row[1] == "running");
    daemon.cli(&["eval", "svc", "(panic \"on purpose\")"]);
    let row = daemon.until("svc", "restarted", |row| {
        row[1] == "running" && row[2] == "1"
    });
    assert!(
        row[4..].join(" ").starts_with("panicked: on purpose"),
        "{row:?}"
    );
}

/// A bundled package as a service (0290): no start file on disk, only a manifest
/// whose package is the bundle and whose initial_state names the start file
/// inside it, with its args. The daemon starts it, waits for that start file's
/// outcome, and counts a failing one as a failed start, as for a start file on
/// disk. A service that gives both a start file and a manifest naming one is
/// refused, so a start file never runs twice.
#[test]
fn a_bundled_package_runs_as_a_service() {
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-package-files", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    sources.insert(
        "app/good.wisp".into(),
        "(define booted (string-append \"up as \" (start-arg \"role\")))\n".into(),
    );
    sources.insert("app/bad.wisp".into(), "(no-such-function 1)\n".into());
    let package = wisp_interpreter_actor::bundle::build_built_in(
        &sources,
        &dir.join("pkg"),
        &wisp_interpreter_actor::bundle::Shape::whole(),
    )
    .unwrap();
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let manifest = |name: &str, state: &str| {
        let path = dir.join(format!("{name}.toml"));
        let text = stock
            .replace(
                "package = \"./actor.wasm\"",
                &format!("package = \"{}\"", package.display()),
            )
            .replace(
                "name = \"wisp-interpreter\"",
                &format!("name = \"{name}\"\ninitial_state = \"{state}\""),
            );
        std::fs::write(&path, text).unwrap();
        path.display().to_string()
    };
    let good = manifest("good", "start app/good.wisp\\narg role web");
    let bad = manifest("bad", "start app/bad.wisp");

    let daemon = Daemon::start(
        "package",
        &[("svc/start.wisp", GOOD)],
        &format!(
            "[[service]]\nname = \"web\"\nmanifest = {good:?}\n\n\
             [[service]]\nname = \"broken\"\nmanifest = {bad:?}\nmax_restarts = 0\n\n\
             [[service]]\nname = \"twice\"\nstart = \"svc/start.wisp\"\nmanifest = {good:?}\nmax_restarts = 0\n"
        ),
    );
    daemon.until("web", "running", |row| row[1] == "running");
    assert_eq!(daemon.ok(&["eval", "web", "booted"]), "up as web");
    let broken = daemon.until("broken", "given up", |row| row[1] == "given-up");
    assert!(broken.join(" ").contains("no-such-function"), "{broken:?}");
    let twice = daemon.until("twice", "given up", |row| row[1] == "given-up");
    assert!(twice.join(" ").contains("leave out start"), "{twice:?}");
}

/// The import and export names of a wasm module's sections 2 (imports, by module)
/// and 7 (exports), read by hand.
fn wasm_names(wasm: &[u8]) -> (std::collections::BTreeSet<String>, Vec<String>) {
    fn leb(b: &[u8], i: &mut usize) -> u32 {
        let (mut r, mut s) = (0u32, 0);
        loop {
            let x = b[*i];
            *i += 1;
            r |= ((x & 0x7f) as u32) << s;
            s += 7;
            if x < 0x80 {
                return r;
            }
        }
    }
    fn name(b: &[u8], i: &mut usize) -> String {
        let n = leb(b, i) as usize;
        let s = String::from_utf8_lossy(&b[*i..*i + n]).to_string();
        *i += n;
        s
    }
    let (mut imports, mut exports) = (std::collections::BTreeSet::new(), Vec::new());
    let mut i = 8;
    while i < wasm.len() {
        let id = wasm[i];
        i += 1;
        let size = leb(wasm, &mut i) as usize;
        let end = i + size;
        if id == 2 {
            let mut j = i;
            for _ in 0..leb(wasm, &mut j) {
                imports.insert(name(wasm, &mut j));
                name(wasm, &mut j);
                match wasm[j] {
                    0 => {
                        j += 1;
                        leb(wasm, &mut j);
                    }
                    kind => panic!("an import of kind {kind}"),
                }
            }
        }
        if id == 7 {
            let mut j = i;
            for _ in 0..leb(wasm, &mut j) {
                exports.push(name(wasm, &mut j));
                j += 1;
                leb(wasm, &mut j);
            }
        }
        i = end;
    }
    (imports, exports)
}

/// A package built for a manifest (0305) imports exactly that manifest's
/// interfaces and no evaluate, still runs as a service (its start outcome comes
/// from its own export), and a verb for an interface it lacks is an ordinary
/// Wisp error: 'theater:simple/filesystem is not granted to this package'.
#[test]
fn a_package_built_for_a_manifest_imports_only_its_handlers() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-shaped-files", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    sources.insert(
        "app/ok.wisp".into(),
        "(define tick-name \"t\")\n\
         (define denied (match (fs-read \"x\") ((ok v) (error \"filesystem answered\")) ((err e) e)))\n"
            .into(),
    );
    sources.insert(
        "app/show.wisp".into(),
        "(match (fs-read \"x\") ((ok v) (error \"filesystem answered\")) ((err e) (error e)))\n"
            .into(),
    );
    let types = vec!["self".to_string(), "timer".to_string()];
    let shape = wisp_interpreter_actor::bundle::Shape::for_handlers(&types, false).unwrap();
    let package =
        wisp_interpreter_actor::bundle::build_built_in(&sources, &dir.join("pkg"), &shape).unwrap();
    let (imports, exports) = wasm_names(&std::fs::read(&package).unwrap());
    // granite:crypto/core isn't here either: build composed granite-crypto in (0305)
    assert_eq!(
        imports.into_iter().collect::<Vec<_>>(),
        ["theater:simple/self", "theater:simple/timer"]
    );
    assert!(
        !exports.iter().any(|e| e == "theater:simple/wisp.evaluate"),
        "{exports:?}"
    );
    assert!(
        exports
            .iter()
            .any(|e| e == "theater:simple/wisp.start-outcome"),
        "{exports:?}"
    );
    let manifest = |name: &str, start: &str| {
        let path = dir.join(format!("{name}.toml"));
        std::fs::write(
            &path,
            format!(
                "name = \"{name}\"\nversion = \"0.1.0\"\npackage = \"{}\"\n\
                 initial_state = \"start {start}\"\n\n\
                 [[handler]]\ntype = \"self\"\n\n[[handler]]\ntype = \"timer\"\n",
                package.display()
            ),
        )
        .unwrap();
        path.display().to_string()
    };
    let ok = manifest("shaped", "app/ok.wisp");
    let show = manifest("shows", "app/show.wisp");
    let daemon = Daemon::start(
        "shaped",
        &[("svc/start.wisp", GOOD)],
        &format!(
            "[[service]]\nname = \"shaped\"\nmanifest = {ok:?}\n\n\
             [[service]]\nname = \"shows\"\nmanifest = {show:?}\nmax_restarts = 0\n"
        ),
    );
    daemon.until("shaped", "running", |row| row[1] == "running");
    let shown = daemon.until("shows", "given up", |row| row[1] == "given-up");
    assert!(
        shown
            .join(" ")
            .contains("theater:simple/filesystem is not granted to this package"),
        "{shown:?}"
    );
}

/// Compiled Wisp M2: a module compiled into a bundle (Shape::compile). Interpreted code
/// requires it and calls it as usual; the calls go to its package, composed into the actor.
/// The package's exports stay inside the actor (lux): the actor exports only its own.
#[test]
fn a_compiled_module_runs_inside_its_bundle() {
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-compiled-files", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    sources.insert(
        "app/contracted.wisp".into(),
        std::fs::read_to_string(actor.join("../../tests/fixtures/wisp-m2/contracted.wisp"))
            .unwrap(),
    );
    sources.insert(
        "app/main.wisp".into(),
        "(require contracted \"./contracted.wisp\")\n(define booted (classify -3))\n".into(),
    );
    let mut shape = wisp_interpreter_actor::bundle::Shape::whole();
    shape.compile = vec![wisp_interpreter_actor::bundle::CompiledModule::parse(
        "app/contracted.wisp",
    )];
    let package =
        wisp_interpreter_actor::bundle::build_built_in(&sources, &dir.join("pkg"), &shape).unwrap();
    let (imports, exports) = wasm_names(&std::fs::read(&package).unwrap());
    assert!(
        !imports.iter().any(|i| i.starts_with("wisp:module/")),
        "the package's interface is linked, not imported: {imports:?}"
    );
    assert!(
        !exports.iter().any(|e| e.contains("wisp:module/")),
        "a compiled module's exports must stay inside the actor: {exports:?}"
    );
    // exactly the actor's own exports (lux): the same bundle interpreted exports the same
    // names, so no outside caller can reach a compiled export (or give it its own budget)
    let plain = wisp_interpreter_actor::bundle::build_built_in(
        &sources,
        &dir.join("plain"),
        &wisp_interpreter_actor::bundle::Shape::whole(),
    )
    .unwrap();
    let (_, plain_exports) = wasm_names(&std::fs::read(&plain).unwrap());
    let (mut got, mut want) = (exports.clone(), plain_exports);
    got.sort();
    want.sort();
    assert_eq!(
        got, want,
        "the compiled bundle's exports are the actor's own"
    );
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let manifest = dir.join("compiled.toml");
    std::fs::write(
        &manifest,
        stock
            .replace(
                "package = \"./actor.wasm\"",
                &format!("package = \"{}\"", package.display()),
            )
            .replace(
                "name = \"wisp-interpreter\"",
                "name = \"compiled\"\ninitial_state = \"start app/main.wisp\"",
            ),
    )
    .unwrap();
    let daemon = Daemon::start(
        "compiled",
        &[],
        &format!(
            "[[service]]\nname = \"cm\"\nmanifest = {:?}\n",
            manifest.display().to_string()
        ),
    );
    daemon.until("cm", "running", |row| row[1] == "running");
    // interpreted code calling the compiled module
    assert_eq!(daemon.ok(&["eval", "cm", "booted"]), "neg");
    assert_eq!(daemon.ok(&["eval", "cm", "(classify 5)"]), "pos");
    let both = |args: &[&str]| {
        let out = daemon.cli(args);
        format!("{}{}", text(&out.stdout), text(&out.stderr))
    };
    // a wrong-typed argument is refused before the call, blaming the caller
    let wrong = both(&["eval", "cm", "(classify \"x\")"]);
    assert!(
        wrong.contains("contracted/classify: argument 1 must be s32"),
        "{wrong}"
    );
    // the package's work counts against the evaluation's step limit
    let spun = both(&["eval", "cm", "(spin 1)"]);
    assert!(spun.contains("evaluation step limit"), "{spun}");
    // a result outside its contract is refused, blaming the module
    let lied = both(&["eval", "cm", "(liar 7)"]);
    assert!(
        lied.contains("contracted/liar returned a value its contract string doesn't admit"),
        "{lied}"
    );
    // however the package fails, the evaluation that called it releases what it opened
    for call in ["(classify \"x\")", "(spin 1)", "(liar 7)"] {
        let failed = both(&[
            "eval",
            "cm",
            &format!("(set-interval \"lost\" 600000) {call}"),
        ]);
        assert!(failed.contains("error"), "{call}: {failed}");
        assert_eq!(daemon.ok(&["eval", "cm", "(handles)"]), "()", "{call}");
    }
}

/// Compiled Wisp M2 with records and results: field PR 104's eventmodel compiled into a
/// bundle. Interpreted code requires it and reads what its package answers as it reads the
/// interpreted module's: (ok event) or (err "error: why"), matched, and the event's fields
/// read with the record's own accessors, which require declared from the compiled module.
#[test]
fn a_compiled_module_answers_records_its_requirer_reads() {
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let fixture = actor.join("../../tests/fixtures/wisp-m2/field-104");
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-compiled-records", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    for f in ["eventmodel.wisp", "summary.wisp"] {
        sources.insert(
            format!("app/{f}"),
            std::fs::read_to_string(fixture.join(f)).unwrap(),
        );
    }
    let valid = std::fs::read_to_string(fixture.join("corpus/valid-parents-links.txt")).unwrap();
    let short = std::fs::read_to_string(fixture.join("corpus/author-short.txt")).unwrap();
    let quoted = |t: &str| format!("\"{}\"", t.replace('\\', "\\\\").replace('\n', "\\n"));
    sources.insert(
        "app/main.wisp".into(),
        format!(
            "(require summary \"./summary.wisp\")\n(require eventmodel \"./eventmodel.wisp\")\n(define valid {})\n(define short {})\n",
            quoted(&valid),
            quoted(&short)
        ),
    );
    let mut shape = wisp_interpreter_actor::bundle::Shape::whole();
    shape.compile = vec![wisp_interpreter_actor::bundle::CompiledModule::parse(
        "app/eventmodel.wisp",
    )];
    let package =
        wisp_interpreter_actor::bundle::build_built_in(&sources, &dir.join("pkg"), &shape).unwrap();
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let manifest = dir.join("records.toml");
    std::fs::write(
        &manifest,
        stock
            .replace(
                "package = \"./actor.wasm\"",
                &format!("package = \"{}\"", package.display()),
            )
            .replace(
                "name = \"wisp-interpreter\"",
                "name = \"records\"\ninitial_state = \"start app/main.wisp\"",
            ),
    )
    .unwrap();
    let daemon = Daemon::start(
        "records",
        &[],
        &format!(
            "[[service]]\nname = \"cr\"\nmanifest = {:?}\n",
            manifest.display().to_string()
        ),
    );
    daemon.until("cr", "running", |row| row[1] == "running");
    // the interpreted summary over the compiled parser: the line field's test-eventmodel gives
    let want = std::fs::read_to_string(fixture.join("corpus/expected")).unwrap();
    let line = |case: &str| {
        want.lines()
            .find_map(|l| l.strip_prefix(&format!("{case}\t")))
            .unwrap()
            .to_string()
    };
    assert_eq!(
        daemon.ok(&["eval", "cr", "(summary valid)"]),
        line("valid-parents-links")
    );
    assert_eq!(
        daemon.ok(&["eval", "cr", "(summary short)"]),
        line("author-short")
    );
    // the record is the interpreter's own: its accessors, its type, and match on it
    let e = "(match (event-parse \"id\" \"sig\" valid) ((ok e) e) ((err w) w))";
    assert_eq!(
        daemon.ok(&["eval", "cr", &format!("(event.scope {e})")]),
        "x/a"
    );
    assert_eq!(
        daemon.ok(&["eval", "cr", &format!("(length (event.parents {e}))")]),
        "2"
    );
    assert_eq!(
        daemon.ok(&["eval", "cr", "(scope-covers? \"seen/abc\" \"seen/abc/x\")"]),
        "true"
    );
}

/// Compiled Wisp M3: a compiled module calls host functions (the filesystem, granite-crypto)
/// through the interpreter's own wrappers, under its actor's grants. The bundle refuses its
/// package when its import list doesn't name the filesystem, or when the actor's manifest
/// doesn't grant it (lux); listed and granted, interpreted code calls it, and the package's
/// file round trip and hash agree with the interpreter's own.
#[test]
fn a_compiled_module_calls_host_functions_its_list_and_manifest_allow() {
    use wisp_interpreter_actor::bundle::{CompiledModule, Shape};
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-compiled-host", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    sources.insert(
        "app/hostcalls.wisp".into(),
        std::fs::read_to_string(actor.join("../../tests/fixtures/wisp-m2/hostcalls.wisp")).unwrap(),
    );
    sources.insert(
        "app/main.wisp".into(),
        "(require hostcalls \"./hostcalls.wisp\")\n".into(),
    );
    let build = |shape: &Shape, name: &str| {
        wisp_interpreter_actor::bundle::build_built_in(&sources, &dir.join(name), shape)
    };
    // no import list: refused
    let mut unlisted = Shape::whole();
    unlisted.compile = vec![CompiledModule::parse("app/hostcalls.wisp")];
    let why = format!("{:#}", build(&unlisted, "unlisted").unwrap_err());
    assert!(
        why.contains("imports theater:simple/filesystem, which its import list doesn't name"),
        "{why}"
    );
    // listed, but the actor's manifest doesn't grant the filesystem: refused
    let fs = "app/hostcalls.wisp=theater:simple/filesystem";
    let mut ungranted = Shape::whole();
    ungranted.keep = Some(["theater:simple/runtime".to_string()].into_iter().collect());
    ungranted.compile = vec![CompiledModule::parse(fs)];
    let why = format!("{:#}", build(&ungranted, "ungranted").unwrap_err());
    assert!(
        why.contains("imports theater:simple/filesystem, which the actor's manifest doesn't grant"),
        "{why}"
    );
    // listed and granted: built, and run
    let mut shape = Shape::whole();
    shape.compile = vec![CompiledModule::parse(fs)];
    let package = build(&shape, "pkg").unwrap();
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let manifest = dir.join("host.toml");
    // the handler's root is the daemon's own filesystem root (Daemon::start makes it)
    let files = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-host", std::process::id()))
        .join("fs");
    std::fs::write(
        &manifest,
        stock
            .replace(
                "package = \"./actor.wasm\"",
                &format!("package = \"{}\"", package.display()),
            )
            .replace(
                "name = \"wisp-interpreter\"",
                "name = \"host\"\ninitial_state = \"start app/main.wisp\"",
            )
            + &format!(
                "\n[[handler]]\ntype = \"filesystem\"\npath = {:?}\n",
                files.display().to_string()
            ),
    )
    .unwrap();
    let daemon = Daemon::start(
        "host",
        &[],
        &format!(
            "[[service]]\nname = \"ch\"\nmanifest = {:?}\n",
            manifest.display().to_string()
        ),
    );
    daemon.until("ch", "running", |row| row[1] == "running");
    let hash = daemon.ok(&["eval", "ch", "(sha256 \"hello from m3\")"]);
    assert_eq!(hash.len(), 64, "{hash}");
    assert_eq!(
        daemon.ok(&["eval", "ch", "(round-trip \"m3.txt\" \"hello from m3\")"]),
        // the package's result has its contract's type, (result string string)
        format!("(ok \"{hash}\")")
    );
    // the package's start ran its unused define with an effect (in source order, as at load)
    assert_eq!(
        daemon.ok(&["eval", "ch", "(fs-read-text \"loaded.txt\")"]),
        "(ok \"loaded\")"
    );
    // the package wrote the file through the actor's own filesystem grant
    assert_eq!(
        daemon.ok(&["eval", "ch", "(fs-read-text \"m3.txt\")"]),
        "(ok \"hello from m3\")"
    );
    assert_eq!(daemon.ok(&["eval", "ch", "(present? \"m3.txt\")"]), "true");
    assert_eq!(
        daemon.ok(&["eval", "ch", "(present? \"absent.txt\")"]),
        "false"
    );
    // a host record (fs-list's dir-entry) read in the package, by match as store.wisp's
    // dir-names does and by its accessor, as the interpreter reads it (ivo)
    daemon.ok(&["eval", "ch", "(fs-write \"m3b.txt\" \"y\")"]);
    daemon.ok(&["eval", "ch", "(require list \"std/list.wisp\")"]);
    let interpreted = daemon.ok(&[
        "eval",
        "ch",
        "(match (fs-list \".\") ((ok es) (map (lambda (e) (match e ((dir-entry name dir) name))) es)) ((err e) e))",
    ]);
    assert!(interpreted.contains("m3b.txt"), "{interpreted}");
    let by_match = daemon.ok(&["eval", "ch", "(names \".\")"]);
    let by_accessor = daemon.ok(&["eval", "ch", "(names-by-accessor \".\")"]);
    assert_eq!(by_match, by_accessor);
    for name in ["m3.txt", "m3b.txt"] {
        assert!(by_match.contains(name), "{by_match}");
    }
    // a loop of host calls in the package ends at the caller's step limit (lux); a small
    // limit, so the test doesn't spend minutes on host calls reaching the default one
    daemon.ok(&["eval", "ch", "(step-limit 20000)"]);
    let looped = daemon.cli(&["eval", "ch", "(poll-forever \"m3.txt\")"]);
    let looped = format!("{}{}", text(&looped.stdout), text(&looped.stderr));
    assert!(looped.contains("evaluation step limit"), "{looped}");
}

/// Compiled Wisp M3 (lux, tova): every host verb store.wisp uses, given a bad argument, is
/// refused the same way compiled as interpreted, because compiled code calls the same
/// wrappers. One daemon runs the same bundle twice, hostbad compiled in one and interpreted
/// in the other, with the same filesystem and keys grants; every call prints the same.
#[test]
fn bad_host_arguments_are_refused_the_same_compiled_and_interpreted() {
    use wisp_interpreter_actor::bundle::{CompiledModule, Shape};
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-host-bad", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    sources.insert(
        "app/hostbad.wisp".into(),
        std::fs::read_to_string(actor.join("../../tests/fixtures/wisp-m2/hostbad.wisp")).unwrap(),
    );
    sources.insert(
        "app/main.wisp".into(),
        "(require hostbad \"./hostbad.wisp\")\n".into(),
    );
    let mut compiled = Shape::whole();
    compiled.compile = vec![CompiledModule::parse(
        "app/hostbad.wisp=theater:simple/filesystem,theater:simple/keys,theater:simple/message-server-host",
    )];
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-hostbad", std::process::id()));
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let mut services = format!(
        "[keys]\ndir = {:?}\n\n",
        dir.join("keys").display().to_string()
    );
    for (name, shape) in [("hc", &compiled), ("hi", &Shape::whole())] {
        let package =
            wisp_interpreter_actor::bundle::build_built_in(&sources, &dir.join(name), shape)
                .unwrap();
        let manifest = dir.join(format!("{name}.toml"));
        std::fs::write(
            &manifest,
            stock
                .replace(
                    "package = \"./actor.wasm\"",
                    &format!("package = \"{}\"", package.display()),
                )
                .replace(
                    "name = \"wisp-interpreter\"",
                    &format!("name = \"{name}\"\ninitial_state = \"start app/main.wisp\""),
                )
                + &format!(
                    "\n[[handler]]\ntype = \"filesystem\"\npath = {:?}\n",
                    root.join("fs").display().to_string()
                ),
        )
        .unwrap();
        services.push_str(&format!(
            "[[service]]\nname = \"{name}\"\nmanifest = {:?}\n\n",
            manifest.display().to_string()
        ));
    }
    std::fs::create_dir_all(dir.join("keys")).unwrap();
    let daemon = Daemon::start("hostbad", &[], &services);
    for name in ["hc", "hi"] {
        daemon.until(name, "running", |row| row[1] == "running");
    }
    let both = |session: &str, form: &str| {
        let out = daemon.cli(&["eval", session, form]);
        format!("{}{}", text(&out.stdout), text(&out.stderr))
    };
    for f in [
        "read-outside",
        "write-outside",
        "durable-outside",
        "append-outside",
        "mkdir-outside",
        "list-outside",
        "exists-outside",
        "delete-outside",
        "write-not-string",
        "read-no-path",
        "append-one-arg",
        "key-new-escape",
        "key-new-empty",
        "key-public-missing",
        "sign-missing",
        "sign-not-string",
        "sha256-number",
        "verify-bad-hex",
        "send-nobody",
        "send-not-string",
        "request-nobody",
    ] {
        let form = format!("({f})");
        let (c, i) = (both("hc", &form), both("hi", &form));
        eprintln!("{f}: {}", i.trim());
        assert_eq!(c, i, "{f}: compiled and interpreted differ");
    }
}

/// Compiled Wisp M3: a compiled module whose contracts name a record a module it requires
/// declares (wrapper's parse answers eventmodel's event; author-of takes one). require
/// declares that record here, so the event crosses out of the package and back in.
#[test]
fn a_required_modules_record_crosses_out_and_back() {
    use wisp_interpreter_actor::bundle::{CompiledModule, Shape};
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let fixture = actor.join("../../tests/fixtures/wisp-m2/field-104");
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-required-record", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    for f in ["eventmodel.wisp", "wrapper.wisp"] {
        sources.insert(
            format!("app/{f}"),
            std::fs::read_to_string(fixture.join(f)).unwrap(),
        );
    }
    let valid = std::fs::read_to_string(fixture.join("corpus/valid.txt")).unwrap();
    sources.insert(
        "app/main.wisp".into(),
        format!(
            "(require wrapper \"./wrapper.wisp\")\n(define valid \"{}\")\n",
            valid.replace('\\', "\\\\").replace('\n', "\\n")
        ),
    );
    let mut shape = Shape::whole();
    shape.compile = vec![CompiledModule::parse("app/wrapper.wisp")];
    let package =
        wisp_interpreter_actor::bundle::build_built_in(&sources, &dir.join("pkg"), &shape).unwrap();
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let manifest = dir.join("required.toml");
    std::fs::write(
        &manifest,
        stock
            .replace(
                "package = \"./actor.wasm\"",
                &format!("package = \"{}\"", package.display()),
            )
            .replace(
                "name = \"wisp-interpreter\"",
                "name = \"required\"\ninitial_state = \"start app/main.wisp\"",
            ),
    )
    .unwrap();
    let daemon = Daemon::start(
        "required",
        &[],
        &format!(
            "[[service]]\nname = \"rr\"\nmanifest = {:?}\n",
            manifest.display().to_string()
        ),
    );
    daemon.until("rr", "running", |row| row[1] == "running");
    assert_eq!(
        daemon.ok(&[
            "eval",
            "rr",
            "(match (parse valid) ((ok e) (author-of e)) ((err why) why))"
        ]),
        "a".repeat(64)
    );
    // the event is a value of the type require declared
    assert_eq!(
        daemon.ok(&[
            "eval",
            "rr",
            "(match (parse \"not an event\") ((ok e) \"parsed\") ((err why) why))"
        ]),
        "error: not a field 1 event"
    );
}

/// Compiled Wisp M3, lux's differential before any node admits compiled: field's store (at
/// 2009b96) compiled and interpreted, in two services of one daemon with the same keys, admits
/// the same signed events (valid ones, a chain, duplicates, bad signatures, changed texts,
/// missing parents, malformed headers, an id.* event, and seeded mutations, each signed) with
/// the same answers, and stores the same bytes: each admitted event's file, and the ids tree.
/// Seen events differ by design (each is stamped with the time), so they aren't compared.
#[test]
fn compiled_store_admits_as_the_interpreter_does() {
    use sha2::{Digest, Sha256};
    use wisp_interpreter_actor::bundle::{CompiledModule, Shape};
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let fixture = actor.join("../../tests/fixtures/wisp-m3/field-2009b96");
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-admit-diff", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(dir.join("keys")).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    for f in [
        "paths.wisp",
        "idmodel.wisp",
        "eventmodel.wisp",
        "store.wisp",
    ] {
        sources.insert(
            format!("app/{f}"),
            std::fs::read_to_string(fixture.join(f)).unwrap(),
        );
    }
    sources.insert(
        "app/main.wisp".into(),
        "(require store \"./store.wisp\")\n(define admit (lambda (sig text) (field-admit \"n\" sig text)))\n".into(),
    );
    let mut compiled = Shape::whole();
    compiled.compile = vec![CompiledModule::parse(
        "app/store.wisp=theater:simple/filesystem,theater:simple/keys,theater:simple/message-server-host,theater:simple/timer",
    )];
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-admitdiff", std::process::id()));
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let mut services = format!(
        "[keys]\ndir = {:?}\n\n",
        dir.join("keys").display().to_string()
    );
    for (name, shape) in [("sc", &compiled), ("si", &Shape::whole())] {
        let package =
            wisp_interpreter_actor::bundle::build_built_in(&sources, &dir.join(name), shape)
                .unwrap();
        let manifest = dir.join(format!("{name}.toml"));
        std::fs::write(
            &manifest,
            stock
                .replace(
                    "package = \"./actor.wasm\"",
                    &format!("package = \"{}\"", package.display()),
                )
                .replace(
                    "name = \"wisp-interpreter\"",
                    &format!("name = \"{name}\"\ninitial_state = \"start app/main.wisp\""),
                )
                + &format!(
                    "\n[[handler]]\ntype = \"filesystem\"\npath = {:?}\n",
                    root.join("fs").join(name).display().to_string()
                ),
        )
        .unwrap();
        services.push_str(&format!(
            "[[service]]\nname = \"{name}\"\nmanifest = {:?}\n\n",
            manifest.display().to_string()
        ));
    }
    let daemon = Daemon::start(
        "admitdiff",
        &[("sc/.keep", ""), ("si/.keep", "")],
        &services,
    );
    for name in ["sc", "si"] {
        daemon.until(name, "running", |row| row[1] == "running");
    }
    let wisp_string = |t: &str| {
        format!(
            "\"{}\"",
            t.replace('\\', "\\\\")
                .replace('"', "\\\"")
                .replace('\n', "\\n")
        )
    };
    let unquote = |s: String| s.trim().trim_matches('"').to_string();
    for name in ["sc", "si"] {
        daemon.ok(&["eval", name, "(field-start \"n\")"]);
    }
    let author = unquote(daemon.ok(&[
        "eval",
        "si",
        "(match (key-new \"a\") ((ok p) p) ((err e) e))",
    ]));
    assert_eq!(author.len(), 64, "{author}");
    let sign = |text: &str| {
        let id: String = Sha256::digest(text.as_bytes())
            .iter()
            .map(|b| format!("{b:02x}"))
            .collect();
        let sig = unquote(daemon.ok(&[
            "eval",
            "si",
            &format!("(match (sign \"a\" \"{id}\") ((ok s) s) ((err e) e))"),
        ]));
        (id, sig)
    };
    let event = |scope: &str, kind: &str, parents: &[&str], body: &str| {
        let mut t =
            format!("field 1\nauthor {author}\nscope {scope}\nkind {kind}\ntime 1700000000000\n");
        for p in parents {
            t.push_str(&format!("parent {p}\n"));
        }
        t.push_str(&format!("body {}\n{body}", body.len()));
        t
    };
    // (label, sig, text)
    let mut cases: Vec<(String, String, String)> = Vec::new();
    let first = event("x/a", "x.note", &[], "one");
    let (first_id, first_sig) = sign(&first);
    cases.push(("valid".into(), first_sig.clone(), first.clone()));
    let child = event("x/a", "x.note", &[&first_id], "two");
    let (_, child_sig) = sign(&child);
    cases.push(("child".into(), child_sig, child));
    cases.push(("duplicate".into(), first_sig.clone(), first.clone()));
    cases.push((
        "bad signature".into(),
        "ab".repeat(64),
        event("x/a", "x.note", &[], "three"),
    ));
    cases.push((
        "changed after signing".into(),
        first_sig,
        first.replace("one", "ONE"),
    ));
    let gone = "cd".repeat(32);
    for (label, text) in [
        ("missing parent", event("x/a", "x.note", &[&gone], "four")),
        ("bad scope", event("X/A", "x.note", &[], "five")),
        ("empty kind", event("x/a", "", &[], "six")),
        (
            "id event",
            event("id/alpha", "id.register", &[], "name alpha"),
        ),
        ("not an event", "hello".to_string()),
    ] {
        let (_, sig) = sign(&text);
        cases.push((label.into(), sig, text));
    }
    // seeded mutations of a valid text, each signed as it is
    let base = event("x/b", "x.note", &[], "mutate me");
    let mut seed = 0x5eed_0306u64;
    let mut next = |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    for k in 0..24 {
        let mut lines: Vec<String> = base.split('\n').map(String::from).collect();
        let i = next(lines.len());
        match next(4) {
            0 => {
                lines.remove(i);
            }
            1 => {
                let cut = next(lines[i].len() + 1);
                lines[i].truncate(cut)
            }
            2 => lines[i] = format!("{}{}", lines[i], next(10)),
            _ => lines.insert(i, ["parent ", "link x", "kind a", "time 1"][next(4)].into()),
        }
        let text = lines.join("\n");
        let (_, sig) = sign(&text);
        cases.push((format!("mutation {k}"), sig, text));
    }
    let both = |session: &str, form: &str| {
        let out = daemon.cli(&["eval", session, form]);
        format!("{}{}", text(&out.stdout), text(&out.stderr))
    };
    let mut admitted = Vec::new();
    for (label, sig, text) in &cases {
        let form = format!("(admit \"{sig}\" {})", wisp_string(text));
        let (c, i) = (both("sc", &form), both("si", &form));
        assert_eq!(c, i, "{label}: compiled and interpreted answer differently");
        let answer = unquote(i);
        if answer.len() == 64 && !answer.contains(' ') {
            admitted.push(answer);
        }
    }
    assert!(admitted.len() >= 3, "too few admitted: {admitted:?}");
    // the same stored bytes: each admitted event's file, and the ids tree
    let fs = root.join("fs");
    for id in &admitted {
        let rel = format!("field/events/{}/{}", &id[..2], &id[2..]);
        let (c, i) = (
            std::fs::read(fs.join("sc").join(&rel)),
            std::fs::read(fs.join("si").join(&rel)),
        );
        assert!(c.is_ok(), "{rel} missing compiled");
        assert_eq!(c.unwrap(), i.unwrap(), "{rel}");
    }
    let tree = |d: &Path| {
        let mut out = std::collections::BTreeMap::new();
        let mut stack = vec![d.to_path_buf()];
        while let Some(p) = stack.pop() {
            for e in std::fs::read_dir(&p).into_iter().flatten().flatten() {
                let path = e.path();
                if path.is_dir() {
                    stack.push(path);
                } else {
                    out.insert(
                        path.strip_prefix(d).unwrap().to_path_buf(),
                        std::fs::read(&path).unwrap(),
                    );
                }
            }
        }
        out
    };
    assert_eq!(
        tree(&fs.join("sc/field/ids")),
        tree(&fs.join("si/field/ids")),
        "the ids trees differ"
    );
    eprintln!("{} cases, {} admitted", cases.len(), admitted.len());
}

/// A bundle never runs two copies of a module's state (lux, tova, ilse, ivo). A module that
/// may keep state (any non-lambda define beyond literals and pure builtins: a vector, a
/// hash-map, a helper's result, a closure over one), embedded in a compiled package and also
/// required interpreted, is shared: the package exports it, require binds to the package, and
/// a value interpreted code sets is the one the package reads. Embedded in two packages, it is
/// refused. A shared module provides only contracted functions (a value would cross as a
/// copy). A stateless module may be copied freely.
#[test]
fn a_bundle_runs_one_copy_of_a_modules_state() {
    use wisp_interpreter_actor::bundle::{CompiledModule, Shape};
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-one-copy", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    for (path, text) in [
        (
            "app/st.wisp",
            // like field's paths: set once, before first use; a set after use is refused
            "(module st (provide (contract-out (st-set! (-> s32 s32)) (st-get (-> s32)))) (define S (vector 0 0)) (define st-set! (lambda (n) (if (= (vector-ref S 1) 1) -1 (begin (vector-set! S 0 n) n)))) (define st-get (lambda () (begin (vector-set! S 1 1) (vector-ref S 0)))))",
        ),
        (
            "app/user.wisp",
            // AT reads st at user's start, as field's store names (fpath "ids") as it loads;
            // fresh makes a list of a record before any of it exists
            "(module user (provide r (contract-out (peek (-> s32)) (at-load (-> s32)) (fresh (-> (list r))))) (require st \"./st.wisp\") (record r (a s32)) (define AT (st-get)) (define peek (lambda () (st-get))) (define at-load (lambda () AT)) (define fresh (lambda () (list-new r))))",
        ),
        (
            "app/user2.wisp",
            "(module user2 (provide (contract-out (peek2 (-> s32)))) (require st \"./st.wisp\") (define peek2 (lambda () (st-get))))",
        ),
        (
            "app/lib.wisp",
            "(module lib (provide (contract-out (twice (-> s32 s32)))) (define twice (lambda (n) (* n 2))))",
        ),
        (
            "app/user3.wisp",
            "(module user3 (provide (contract-out (four (-> s32)))) (require lib \"./lib.wisp\") (define four (lambda () (twice 2))))",
        ),
        (
            "app/stv.wisp",
            "(module stv (provide (contract-out (N s32) (vget (-> s32)))) (define S (vector 1)) (define N 3) (define vget (lambda () (vector-ref S 0))))",
        ),
        (
            "app/stu.wisp",
            "(module stu (provide uget (contract-out (uget2 (-> s32)))) (define S (vector 1)) (define uget (lambda () 1)) (define uget2 (lambda () (vector-ref S 0))))",
        ),
    ] {
        sources.insert(path.into(), text.into());
    }
    let build = |main: &str, compile: &[&str], name: &str| {
        let mut s = sources.clone();
        s.insert("app/main.wisp".into(), main.into());
        let mut shape = Shape::whole();
        shape.compile = compile.iter().map(|c| CompiledModule::parse(c)).collect();
        wisp_interpreter_actor::bundle::build_built_in(&s, &dir.join(name), &shape)
            .map_err(|e| format!("{e:#}"))
    };
    // which modules may keep state: any constructor, a helper's result, a closure over one
    // (lux, ivo); literals and pure builtins over them don't
    let src = dir.join("judge");
    for (name, define, stateful) in [
        ("hm", "(define T (hash-map))", true),
        ("mv", "(define T (make-vector 2 0))", true),
        (
            "helper",
            "(define fresh (lambda () (vector 0))) (define T (fresh))",
            true,
        ),
        (
            "closure",
            "(define peek-t (let (T (hash-map)) (lambda () T)))",
            true,
        ),
        (
            "pure",
            "(define B (string-ref \"\\n\" 0)) (define N 16384)",
            false,
        ),
    ] {
        std::fs::create_dir_all(&src).unwrap();
        std::fs::write(
            src.join(format!("{name}.wisp")),
            format!("(module {name} (provide (contract-out (one (-> s32)))) {define} (define one (lambda () 1)))"),
        )
        .unwrap();
        std::fs::write(
            src.join(format!("use-{name}.wisp")),
            format!("(module use-{name} (provide (contract-out (uses (-> s32)))) (require {name} \"./{name}.wisp\") (define uses (lambda () (one))))"),
        )
        .unwrap();
        let embedded = granite::compiler::wisp_embedded(
            &src.join(format!("use-{name}.wisp")),
            std::slice::from_ref(&src),
            &Path::new(env!("CARGO_MANIFEST_DIR")).join("../../interpreter/runtime.wisp"),
        )
        .unwrap();
        let m = embedded.iter().find(|e| e.name == name).unwrap();
        assert_eq!(m.stateful, stateful, "{name}");
    }
    // embedded in two packages: refused
    let why = build(
        "(require user \"./user.wisp\")\n(require user2 \"./user2.wisp\")\n",
        &["app/user.wisp", "app/user2.wisp"],
        "two",
    )
    .unwrap_err();
    assert!(
        why.contains("module st may keep state")
            && why.contains("embedded in two compiled packages"),
        "{why}"
    );
    // a shared module provides only contracted functions: a value would cross as a copy
    for (module, needle) in [
        (
            "stv",
            "stv/N: a contracted provide must be a (define N (lambda ...))",
        ),
        ("stu", "uget has none"),
    ] {
        let mut s = sources.clone();
        s.insert(
            format!("app/use-{module}.wisp"),
            format!("(module use-{module} (provide (contract-out (u (-> s32)))) (require {module} \"./{module}.wisp\") (define u (lambda () 1)))"),
        );
        s.insert("app/main.wisp".into(), format!("(require {module} \"./{module}.wisp\")\n(require use-{module} \"./use-{module}.wisp\")\n"));
        let mut shape = Shape::whole();
        shape.compile = vec![CompiledModule::parse(&format!("app/use-{module}.wisp"))];
        let why = wisp_interpreter_actor::bundle::build_built_in(&s, &dir.join(module), &shape)
            .map(|_| ())
            .map_err(|e| format!("{e:#}"))
            .unwrap_err();
        assert!(why.contains(needle), "{module}: {why}");
    }
    // a stateless module shared the same way: copied, and it builds
    build(
        "(require lib \"./lib.wisp\")\n(require user3 \"./user3.wisp\")\n",
        &["app/user3.wisp"],
        "stateless",
    )
    .unwrap();
    // one copy: main sets st's state interpreted, at load, before user is first called, and
    // user's package reads it. Each module's start runs on its own first call (ivo, ilse):
    // st-set! runs st's, not user's, whose AT would use st first and lock it
    let package = build(
        "(require st \"./st.wisp\")\n(define set (st-set! 7))\n(require user \"./user.wisp\")\n(define booted (peek))\n",
        &["app/user.wisp"],
        "one",
    )
    .unwrap();
    // the shared module's exports stay inside the actor (lux): the package exports exactly
    // what the same bundle built interpreted does
    let (imports, exports) = wasm_names(&std::fs::read(&package).unwrap());
    assert!(
        !imports.iter().any(|i| i.starts_with("wisp:module/")),
        "the shared module's interface is linked, not imported: {imports:?}"
    );
    let plain = {
        let mut s = sources.clone();
        s.insert(
            "app/main.wisp".into(),
            "(require st \"./st.wisp\")\n(define set (st-set! 7))\n(require user \"./user.wisp\")\n(define booted (peek))\n".into(),
        );
        wisp_interpreter_actor::bundle::build_built_in(&s, &dir.join("plain"), &Shape::whole())
            .unwrap()
    };
    let (_, plain_exports) = wasm_names(&std::fs::read(&plain).unwrap());
    let (mut got, mut want) = (exports, plain_exports);
    got.sort();
    want.sort();
    assert_eq!(
        got, want,
        "the compiled bundle's exports are the actor's own"
    );
    // and a bundle where nothing requires st, so user's package keeps it unshared: a source
    // read at run time (which the bundle couldn't plan for) can't load a second copy
    // (without user2.wisp: any bundle file may be loaded interpreted, so one that requires st
    // makes the package share it)
    let held = {
        let mut s = sources.clone();
        s.remove("app/user2.wisp");
        s.insert(
            "app/main.wisp".into(),
            "(require user \"./user.wisp\")\n".into(),
        );
        let mut shape = Shape::whole();
        shape.compile = vec![CompiledModule::parse("app/user.wisp")];
        wisp_interpreter_actor::bundle::build_built_in(&s, &dir.join("held"), &shape).unwrap()
    };
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let mut services = String::new();
    for (name, package) in [("one", &package), ("held", &held)] {
        let manifest = dir.join(format!("{name}.toml"));
        std::fs::write(
            &manifest,
            stock
                .replace(
                    "package = \"./actor.wasm\"",
                    &format!("package = \"{}\"", package.display()),
                )
                .replace(
                    "name = \"wisp-interpreter\"",
                    &format!("name = \"{name}\"\ninitial_state = \"start app/main.wisp\""),
                ),
        )
        .unwrap();
        services.push_str(&format!(
            "[[service]]\nname = \"{name}\"\nmanifest = {:?}\n\n",
            manifest.display().to_string()
        ));
    }
    let daemon = Daemon::start("shared-state", &[], &services);
    daemon.until("one", "running", |row| row[1] == "running");
    daemon.until("held", "running", |row| row[1] == "running");
    let out = daemon.cli(&["eval", "held", "(require st \"app/st.wisp\")"]);
    let why = format!("{}{}", text(&out.stdout), text(&out.stderr));
    assert!(
        why.contains("module st keeps its state inside the compiled package user"),
        "{why}"
    );
    assert_eq!(daemon.ok(&["eval", "one", "set"]), "7");
    assert_eq!(daemon.ok(&["eval", "one", "booted"]), "7");
    assert_eq!(daemon.ok(&["eval", "one", "(at-load)"]), "7");
    // a set after use is refused, by the one copy both sides use
    assert_eq!(daemon.ok(&["eval", "one", "(st-set! 9)"]), "-1");
    assert_eq!(daemon.ok(&["eval", "one", "(peek)"]), "7");
    assert_eq!(daemon.ok(&["eval", "one", "(st-get)"]), "7");
    // a (list-new r) before any r exists
    let fresh = daemon.cli(&["eval", "one", "(length (fresh))"]);
    assert_eq!(text(&fresh.stdout).trim(), "0", "{}", text(&fresh.stderr));
}

/// A compiled module's top level runs at require, as an interpreted module's does when it
/// loads (ivo, lux; 0330): require-then-set is refused the same way compiled and interpreted
/// (the module's start, which reads st, has already locked it), and a failing define fails
/// the require itself, not the first call.
#[test]
fn a_compiled_modules_top_level_runs_at_require() {
    use wisp_interpreter_actor::bundle::{CompiledModule, Shape};
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-start-at-require", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    for (path, text) in [
        (
            "app/st.wisp",
            "(module st (provide (contract-out (st-set! (-> s32 s32)) (st-get (-> s32)))) (define S (vector 0 0)) (define st-set! (lambda (n) (if (= (vector-ref S 1) 1) -1 (begin (vector-set! S 0 n) n)))) (define st-get (lambda () (begin (vector-set! S 1 1) (vector-ref S 0)))))",
        ),
        (
            "app/user.wisp",
            "(module user (provide (contract-out (at-load (-> s32)))) (require st \"./st.wisp\") (define AT (st-get)) (define at-load (lambda () AT)))",
        ),
        (
            "app/bad.wisp",
            "(module bad (provide (contract-out (one (-> s32)))) (define X (error \"boom\")) (define one (lambda () 1)))",
        ),
        (
            "app/main.wisp",
            "(require st \"./st.wisp\")\n(require user \"./user.wisp\")\n(define late (st-set! 5))\n",
        ),
    ] {
        sources.insert(path.into(), text.into());
    }
    let mut compiled = Shape::whole();
    compiled.compile = vec![
        CompiledModule::parse("app/user.wisp"),
        CompiledModule::parse("app/bad.wisp"),
    ];
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let mut services = String::new();
    for (name, shape) in [("rc", &compiled), ("ri", &Shape::whole())] {
        let package =
            wisp_interpreter_actor::bundle::build_built_in(&sources, &dir.join(name), shape)
                .unwrap();
        let manifest = dir.join(format!("{name}.toml"));
        std::fs::write(
            &manifest,
            stock
                .replace(
                    "package = \"./actor.wasm\"",
                    &format!("package = \"{}\"", package.display()),
                )
                .replace(
                    "name = \"wisp-interpreter\"",
                    &format!("name = \"{name}\"\ninitial_state = \"start app/main.wisp\""),
                ),
        )
        .unwrap();
        services.push_str(&format!(
            "[[service]]\nname = \"{name}\"\nmanifest = {:?}\n\n",
            manifest.display().to_string()
        ));
    }
    let daemon = Daemon::start("at-require", &[], &services);
    for name in ["rc", "ri"] {
        daemon.until(name, "running", |row| row[1] == "running");
        // user's start ran at its require and used st, so the set after it is refused
        assert_eq!(daemon.ok(&["eval", name, "late"]), "-1", "{name}");
        assert_eq!(daemon.ok(&["eval", name, "(at-load)"]), "0", "{name}");
        // a failing define fails the require, naming the module
        let out = daemon.cli(&["eval", name, "(require bad \"app/bad.wisp\")"]);
        let why = format!("{}{}", text(&out.stdout), text(&out.stderr));
        assert!(
            why.contains("cannot load module bad") && why.contains("boom"),
            "{name}: {why}"
        );
    }
}

/// `bundle --compile` with a relative OUT: the compiled package includes the runtime by its
/// scratch path, which an include resolves relative to the including file, so it must be
/// absolute (a relative OUT failed with "include: cannot open out/x.actor-src.N/out/...").
/// And the package is the same bytes from any OUT.
#[test]
fn a_compiled_bundle_builds_from_a_relative_out() {
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    sources.insert(
        "app/contracted.wisp".into(),
        std::fs::read_to_string(actor.join("../../tests/fixtures/wisp-m2/contracted.wisp"))
            .unwrap(),
    );
    sources.insert(
        "app/main.wisp".into(),
        "(require contracted \"./contracted.wisp\")\n".into(),
    );
    let mut shape = wisp_interpreter_actor::bundle::Shape::whole();
    shape.compile = vec![wisp_interpreter_actor::bundle::CompiledModule::parse(
        "app/contracted.wisp",
    )];
    let rel = format!("target/services-test/{}-relative/pkg", std::process::id());
    std::fs::create_dir_all(Path::new(&rel).parent().unwrap()).unwrap();
    assert!(Path::new(&rel).is_relative());
    let package =
        wisp_interpreter_actor::bundle::build_built_in(&sources, Path::new(&rel), &shape).unwrap();
    assert!(package.exists(), "{}", package.display());
    // the same bytes from any OUT (lux, ivo): the scratch path, now absolute, doesn't reach the
    // wasm, so a release rebuilt elsewhere (field's nix build) matches the published one
    let other = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-relative-other/deeper/pkg", std::process::id()));
    std::fs::create_dir_all(other.parent().unwrap()).unwrap();
    let again = wisp_interpreter_actor::bundle::build_built_in(&sources, &other, &shape).unwrap();
    let (a, b) = (
        std::fs::read(&package).unwrap(),
        std::fs::read(&again).unwrap(),
    );
    assert!(
        a == b,
        "{} and {} differ",
        package.display(),
        again.display()
    );
    let scratch = format!("{}-relative", std::process::id());
    assert!(
        !a.windows(scratch.len()).any(|w| w == scratch.as_bytes()),
        "the package names its build directory"
    );
}

/// A Wisp string is bytes, not UTF-8 text, and a compiled package must carry any bytes as the
/// interpreter does (0334, fern: a non-UTF-8 put-blob trapped field's compiled node). The same
/// bundle compiled and interpreted: non-UTF-8 strings cross into and out of the package (a
/// parameter, a result, a record field, an error message) intact, every byte value included,
/// and after each a valid call still answers (lux: bad then good, in one instance).
#[test]
fn compiled_strings_carry_any_bytes_as_interpreted() {
    use wisp_interpreter_actor::bundle::{CompiledModule, Shape};
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/services-test")
        .join(format!("{}-any-bytes-src", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    sources.insert(
        "app/bl.wisp".into(),
        "(module bl (provide blob (contract-out (blen (-> string s32)) (echo (-> string string)) (wrap (-> string blob)) (unwrap (-> blob string)) (refuse (-> string (result string string))) (boom (-> string s32))))
  (record blob (data string) (n s32))
  (define blen (lambda (s) (string-len s)))
  (define echo (lambda (s) s))
  (define wrap (lambda (s) (blob s (string-len s))))
  (define unwrap (lambda (b) (blob.data b)))
  (define refuse (lambda (s) (err (string-append \"bad: \" s))))
  (define boom (lambda (s) (error (string-append \"boom \" s)))))"
            .into(),
    );
    // every byte value 0..255, as \xHH escapes (the reader gives one raw byte each)
    let all: String = (0..256).map(|i| format!("\\x{i:02x}")).collect();
    sources.insert(
        "app/main.wisp".into(),
        format!(
            "(require bl \"./bl.wisp\")\n(define raw \"a\\xff\\x80b\")\n(define all \"{all}\")\n"
        ),
    );
    let mut compiled = Shape::whole();
    compiled.compile = vec![CompiledModule::parse("app/bl.wisp")];
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    let mut services = String::new();
    for (name, shape) in [("bc", &compiled), ("bi", &Shape::whole())] {
        let package =
            wisp_interpreter_actor::bundle::build_built_in(&sources, &dir.join(name), shape)
                .unwrap();
        let manifest = dir.join(format!("{name}.toml"));
        std::fs::write(
            &manifest,
            stock
                .replace(
                    "package = \"./actor.wasm\"",
                    &format!("package = \"{}\"", package.display()),
                )
                .replace(
                    "name = \"wisp-interpreter\"",
                    &format!("name = \"{name}\"\ninitial_state = \"start app/main.wisp\""),
                ),
        )
        .unwrap();
        services.push_str(&format!(
            "[[service]]\nname = \"{name}\"\nmanifest = {:?}\n\n",
            manifest.display().to_string()
        ));
    }
    let daemon = Daemon::start("any-bytes", &[], &services);
    for name in ["bc", "bi"] {
        daemon.until(name, "running", |row| row[1] == "running");
        let ev = |form: &str| -> String {
            let out = daemon.cli(&["eval", name, form]);
            format!("{}{}", text(&out.stdout), text(&out.stderr))
                .trim()
                .to_string()
        };
        for (form, want) in [
            ("(string-len all)", "256"),
            ("(blen raw)", "4"),
            ("(blen \"after\")", "5"),
            ("(blen all)", "256"),
            ("(string=? (echo raw) raw)", "1"),
            ("(echo \"plain\")", "plain"),
            ("(string=? (echo all) all)", "1"),
            ("(string-len (echo \"\"))", "0"),
            ("(string=? (unwrap (wrap all)) all)", "1"),
            (
                "(match (refuse raw) ((ok v) 0) ((err e) (string=? e (string-append \"bad: \" raw))))",
                "1",
            ),
            ("(blen \"good\")", "4"),
        ] {
            assert_eq!(ev(form), want, "{name}: {form}");
        }
        // a failure whose message holds the bytes: an error, and the next call answers
        let why = ev("(boom raw)");
        assert!(why.contains("boom a"), "{name}: {why}");
        assert_eq!(ev("(blen \"still\")"), "5", "{name}: after a failure");
    }
}
