//! docs/TYPED-ACTOR.md, run as a reader would: its actor, examples/theater-actor.wisp, is
//! compiled, spawned and called from a project folder with the real `theater-repl` binary.
//! So is every other Granite actor in examples/, so that none stops spawning unnoticed.

use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

const ACTOR: &str = include_str!("../../../../examples/theater-actor.wisp");
const MANIFEST: &str = include_str!("../../../../examples/theater-actor.toml");
const GUIDE: &str = include_str!("../../../../docs/TYPED-ACTOR.md");

fn theater_repl(dir: &Path, args: &[&str]) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_theater-repl"));
    command
        .args(args)
        .current_dir(dir)
        .env("HOME", dir)
        .env_remove("THEATER_REPL_PORT")
        .env_remove("RUST_LOG");
    command
}

/// A project folder holding the example, compiled. Its daemon goes down when dropped.
struct Project {
    dir: PathBuf,
    daemon: Child,
}

impl Project {
    fn new(name: &str, source: &str, manifest: &str) -> Self {
        let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
            .join(format!("typed-actor-{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(dir.join("compiled")).unwrap();
        let port = std::net::TcpListener::bind("127.0.0.1:0")
            .unwrap()
            .local_addr()
            .unwrap()
            .port();
        std::fs::write(dir.join(".theater-repl.toml"), format!("port = {port}\n")).unwrap();
        let log = std::fs::File::create(dir.join("serve.log")).unwrap();
        let daemon = theater_repl(&dir, &["serve"])
            .stdin(Stdio::null())
            .stderr(log.try_clone().unwrap())
            .stdout(log)
            .spawn()
            .unwrap();
        let project = Self { dir, daemon };
        project.wait_until_up();
        project.write("theater-actor", source, manifest);
        project
    }

    /// `NAME.toml` and `NAME.wisp`, compiled.
    fn write(&self, name: &str, source: &str, manifest: &str) {
        let manifest = manifest.replace(
            "compiled/theater-actor.wasm",
            &format!("compiled/{name}.wasm"),
        );
        std::fs::write(self.dir.join(format!("{name}.toml")), manifest).unwrap();
        let file = self.dir.join(format!("{name}.wisp"));
        std::fs::write(&file, source).unwrap();
        let out = self.dir.join("compiled").join(name);
        granite::compiler::compile(&file, &out, Default::default()).unwrap();
    }

    fn wait_until_up(&self) {
        let deadline = Instant::now() + Duration::from_secs(60);
        while !theater_repl(&self.dir, &["status"])
            .output()
            .unwrap()
            .status
            .success()
        {
            assert!(Instant::now() < deadline, "the daemon did not come up");
            std::thread::sleep(Duration::from_millis(100));
        }
    }

    fn eval(&self, form: &str) -> String {
        let out = theater_repl(&self.dir, &["eval", form]).output().unwrap();
        assert!(
            out.status.success(),
            "{form}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        String::from_utf8_lossy(&out.stdout).trim().to_string()
    }

    /// Wait for the daemon's output, where actors' log lines go, to hold `line`.
    fn wait_for_log(&self, line: &str) {
        let path = self.dir.join("serve.log");
        let deadline = Instant::now() + Duration::from_secs(20);
        loop {
            let log = std::fs::read_to_string(&path).unwrap_or_default();
            if log.lines().any(|l| l.ends_with(line)) {
                return;
            }
            assert!(Instant::now() < deadline, "no {line:?} in\n{log}");
            std::thread::sleep(Duration::from_millis(50));
        }
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = self.daemon.kill();
        let _ = self.daemon.wait();
        let _ = std::fs::remove_dir_all(&self.dir);
    }
}

#[test]
fn the_guides_actor_starts_logs_ticks_and_answers() {
    let project = Project::new("runs", ACTOR, MANIFEST);
    // The guide's own forms, and the answer it says they give.
    let (_, rest) = GUIDE.split_once("eval - <<'LISP'\n").unwrap();
    let (forms, rest) = rest.split_once("\nLISP\n# ").unwrap();
    assert_eq!(project.eval(forms), rest.lines().next().unwrap());
    project.wait_for_log("greeter: started");
    project.wait_for_log("greeter: tick heartbeat");
    project.wait_for_log("greeter: hello Ada, after nobody");
    // The state is the module's, and is kept between messages.
    let again = forms.lines().last().unwrap().replace("Ada", "Grace");
    assert_eq!(project.eval(&again), "hello Grace, after Ada");
}

/// What the guide says of mistakes: each is refused at spawn, and says so.
#[test]
fn a_mistake_in_the_actor_fails_the_spawn() {
    let project = Project::new("mistakes", ACTOR, MANIFEST);
    let spawn = |name: &str, source: &str, manifest: &str| {
        assert!(source != ACTOR || manifest != MANIFEST, "{name}");
        project.write(name, source, manifest);
        project.eval(&format!("(spawn-actor \"{name}.toml\")"))
    };
    let wrong_type = ACTOR.replace("((msg string)) unit)", "((msg string)) s32)");
    let said = spawn("wrong-type", &wrong_type, MANIFEST);
    let mismatch = "Interface hash mismatch for 'theater:simple/self'";
    assert!(said.contains(mismatch), "{said}");

    let denied = "[[handler]]\ntype = \"timer\"\ndeny = true\n";
    assert!(GUIDE.contains(denied));
    let said = spawn("denied", ACTOR, &format!("{MANIFEST}\n{denied}"));
    assert!(said.contains("theater:simple/timer"), "{said}");

    let init_err = ACTOR.replace(
        "(match (register)",
        "(match (err unit string \"not today\")",
    );
    let said = spawn("init-err", &init_err, MANIFEST);
    assert!(said.contains("not today"), "{said}");
}

/// The guide shows the example whole, so the two can't drift apart.
#[test]
fn the_guide_shows_the_files_the_test_runs() {
    let code = ACTOR.split_once("\n\n").unwrap().1;
    assert!(GUIDE.contains(code), "docs/TYPED-ACTOR.md: the actor");
    assert!(
        GUIDE.contains(MANIFEST),
        "docs/TYPED-ACTOR.md: the manifest"
    );
}

fn examples() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../examples")
}

/// Every file under `dir` with the extension, sorted.
fn files(dir: &Path, extension: &str) -> Vec<PathBuf> {
    let mut found = Vec::new();
    for entry in std::fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            found.extend(files(&path, extension));
        } else if path.extension().is_some_and(|e| e == extension) {
            found.push(path);
        }
    }
    found.sort();
    found
}

/// An example is an actor when it names a Theater interface, to import or to export it.
/// Its manifest is the `.toml` beside it, of the same name.
#[test]
fn every_example_actor_spawns() {
    let actors: Vec<PathBuf> = files(&examples(), "wisp")
        .into_iter()
        .filter(|file| {
            let source = std::fs::read_to_string(file).unwrap();
            source.contains("theater:simple/")
        })
        .collect();
    assert!(actors.contains(&examples().join("theater-actor.wisp")));

    let project = Project::new("examples", ACTOR, MANIFEST);
    let mut failures = Vec::new();
    for file in &actors {
        let name = file.file_stem().unwrap().to_str().unwrap();
        let Ok(manifest) = std::fs::read_to_string(file.with_extension("toml")) else {
            failures.push(format!("{}: no {name}.toml beside it", file.display()));
            continue;
        };
        std::fs::write(project.dir.join(format!("{name}.toml")), manifest).unwrap();
        // Compiled where it is, so that its includes are found.
        let out = project.dir.join("compiled").join(name);
        if let Err(why) = granite::compile(file, &out, Default::default()) {
            failures.push(format!("{name}: {why:#}"));
            continue;
        }
        let said = project.eval(&format!("(spawn-actor \"{name}.toml\")"));
        if !said.starts_with("(ok ") {
            failures.push(format!("{name}: {said}"));
        }
    }
    for manifest in files(&examples(), "toml") {
        if !actors.contains(&manifest.with_extension("wisp")) {
            failures.push(format!("{}: no actor beside it", manifest.display()));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

/// examples/label-store.wisp keeps what is labelled in the host's store, and is used by
/// calling the functions it exports.
#[test]
fn the_label_store_sets_and_gets_labels() {
    let project = Project::new("labels", ACTOR, MANIFEST);
    let read = |file: &str| std::fs::read_to_string(examples().join(file)).unwrap();
    let manifest = read("label-store.toml");
    project.write("label-store", &read("label-store.wisp"), &manifest);
    project.eval(
        "(define store
           (match (spawn-actor \"label-store.toml\") ((ok id) id) ((err e) (error e))))",
    );
    let call = |function: &str, args: &str| {
        project.eval(&format!(
            "(call store \"example:label-store/labels.{function}\" {args})"
        ))
    };
    let first = call("set-label", "\"greeting\" \"hello\"");
    let second = call("set-label", "\"greeting\" \"goodbye\"");
    // The label set to what it was before is a new event, as it has another parent.
    let third = call("set-label", "\"greeting\" \"hello\"");
    assert!(first.contains("sha256:"), "{first}");
    assert!(
        first != second && first != third && second != third,
        "{first} {second} {third}"
    );
    let got = call("get-label", "\"greeting\"");
    assert!(got.contains("(some \"hello\")"), "{got}");
    let none = call("get-label", "\"nobody\"");
    assert!(none.contains("(none)"), "{none}");
    assert_eq!(call("events-count", ""), "(ok 3)");
    // The store is the only participant, and it has seen every event.
    assert_eq!(call("finalized-count", ""), "(ok 3)");
}
