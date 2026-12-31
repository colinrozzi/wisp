//! `wisp/examples/reload-on-save.wisp` through the real `theater-repl` binary: a session
//! that watches another one's module files, and answers `theater-repl wait` with how each
//! reload went.

use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output, Stdio};
use std::time::{Duration, Instant};

const BIN: &str = env!("CARGO_BIN_EXE_theater-repl");

/// A project folder whose session `reloader` watches `main`. Brought down when dropped.
struct Project {
    home: PathBuf,
    dir: PathBuf,
    daemon: Option<Child>,
}

impl Project {
    fn new(name: &str, files: &[(&str, &str)], requires: &[&str]) -> Self {
        let here = Path::new(env!("CARGO_MANIFEST_DIR"));
        let home = here
            .join("target/reload-on-save-test")
            .join(format!("{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&home);
        let dir = home.join("app");
        std::fs::create_dir_all(dir.join("lib")).unwrap();
        std::fs::write(dir.join(".theater-repl.toml"), "").unwrap();
        std::fs::copy(
            here.join("../../examples/reload-on-save.wisp"),
            dir.join("reload-on-save.wisp"),
        )
        .unwrap();
        let mut project = Self {
            home,
            dir,
            daemon: None,
        };
        for (path, text) in files {
            project.save(path, text);
        }
        let log = std::fs::File::create(project.home.join("serve.log")).unwrap();
        let daemon = project.command(&["serve"]).stderr(log).spawn().unwrap();
        project.daemon = Some(daemon);
        let started = Instant::now();
        while !project.cli(&["status"]).status.success() {
            assert!(started.elapsed() < Duration::from_secs(60), "no daemon");
            std::thread::sleep(Duration::from_millis(100));
        }
        for form in requires {
            project.ok(&["eval", form]);
        }
        project.ok(&["new", "reloader"]);
        project.ok(&[
            "eval",
            "reloader",
            "(require reload-on-save \"reload-on-save.wisp\")",
        ]);
        assert_eq!(
            project.ok(&["eval", "reloader", "(reload-on-save \"main\")"]),
            "watching main"
        );
        project
    }

    fn save(&self, path: &str, text: &str) {
        std::fs::write(self.dir.join(path), text).unwrap();
    }

    fn command(&self, args: &[&str]) -> Command {
        let mut command = Command::new(BIN);
        command
            .args(args)
            .current_dir(&self.dir)
            .env("HOME", &self.home)
            .env_remove("XDG_STATE_HOME")
            .env_remove("THEATER_REPL_PORT")
            .stdin(Stdio::null());
        command
    }

    fn cli(&self, args: &[&str]) -> Output {
        self.command(args).output().unwrap()
    }

    fn ok(&self, args: &[&str]) -> String {
        let out = self.cli(args);
        assert!(
            out.status.success(),
            "{args:?}: {}{}",
            text(&out.stdout),
            text(&out.stderr)
        );
        text(&out.stdout)
    }

    /// The next news from the reloader, as an agent would wait for it.
    fn news(&self) -> String {
        self.ok(&["wait", "--timeout", "60", "reloader"])
    }

    /// Several ticks go by with nothing to tell.
    fn quiet(&self) {
        let out = self.cli(&["wait", "--timeout", "4", "reloader"]);
        assert_eq!(out.status.code(), Some(2), "{}", text(&out.stdout));
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        if let Some(daemon) = &mut self.daemon {
            let _ = daemon.kill();
            let _ = daemon.wait();
        }
    }
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).trim().to_string()
}

#[test]
fn a_saved_module_is_reloaded_and_the_result_waited_for() {
    let project = Project::new(
        "save",
        &[(
            "greet.wisp",
            "(module greet (provide hi) (define hi (lambda () 1)))",
        )],
        &["(require greet \"greet.wisp\")"],
    );
    project.quiet();

    // the same size, so only what the file says tells them apart
    project.save(
        "greet.wisp",
        "(module greet (provide hi) (define hi (lambda () 2)))",
    );
    assert_eq!(project.news(), "on-tick: reloaded greet");
    assert_eq!(project.ok(&["eval", "(hi)"]), "2");

    // An error is news too, and the old version stays.
    project.save(
        "greet.wisp",
        "(module greet (provide hi) (define hi (nope)))",
    );
    let news = project.news();
    assert!(
        news.starts_with("on-tick: greet: error:") && news.contains("unbound symbol: nope"),
        "{news}"
    );
    assert_eq!(project.ok(&["eval", "(hi)"]), "2");
    project.quiet();

    project.save("greet.wisp", "(module greet (provide) (define hi 3))");
    assert_eq!(
        project.news(),
        "on-tick: reloaded greet, which no longer provides (hi)"
    );

    // A module required since then is watched too.
    project.save("late.wisp", "(module late (provide n) (define n 1))");
    project.ok(&["eval", "(require late \"late.wisp\")"]);
    project.quiet();
    project.save("late.wisp", "(module late (provide n) (define n 2))");
    assert_eq!(project.news(), "on-tick: reloaded late");
    assert_eq!(project.ok(&["eval", "(+ n 0)"]), "2");

    // The session goes: told once.
    project.ok(&["stop", "main"]);
    assert_eq!(project.news(), "on-tick: there is no session called main");
    project.quiet();
}

#[test]
fn modules_saved_together_are_reloaded_in_the_order_they_need() {
    let project = Project::new(
        "order",
        &[
            ("lib/a.wisp", "(module a (provide x) (define x 1))"),
            ("lib/b.wisp", "(module b (provide y) (define y 1))"),
        ],
        &["(require a \"lib/a.wisp\")", "(require b \"lib/b.wisp\")"],
    );
    // a comes to need b, and a name b didn't have
    let a = "(module a (require (only-in b z) \"./b.wisp\") (provide x) (define x (+ z 1)))";
    let b = "(module b (provide y z) (define y 1) (define z 41))";
    std::fs::write(project.dir.join("lib/b.new"), b).unwrap();
    std::fs::write(project.dir.join("lib/a.new"), a).unwrap();
    for name in ["b", "a"] {
        std::fs::rename(
            project.dir.join(format!("lib/{name}.new")),
            project.dir.join(format!("lib/{name}.wisp")),
        )
        .unwrap();
    }
    let mut news = project.news();
    if !news.contains("reloaded a") {
        // a tick came between the two saves
        news = format!("{news}\n{}", project.news().replace("on-tick: ", ""));
    }
    assert_eq!(news, "on-tick: reloaded b\nreloaded a");
    assert_eq!(project.ok(&["eval", "(+ x 0)"]), "42");
}

/// The mistake is in a file the session never managed to load.
#[test]
fn fixing_a_file_a_failed_module_requires_reloads_it() {
    let project = Project::new(
        "requires",
        &[
            ("lib/top.wisp", "(module top (provide x) (define x 1))"),
            ("lib/new.wisp", "(module new (provide n) (define n (oops)))"),
        ],
        &["(require top \"lib/top.wisp\")"],
    );
    project.save(
        "lib/top.wisp",
        "(module top (require new \"./new.wisp\") (provide x) (define x (+ n 1)))",
    );
    let news = project.news();
    assert!(
        news.starts_with("on-tick: top: error:") && news.contains("unbound symbol: oops"),
        "{news}"
    );
    project.quiet();
    project.save("lib/new.wisp", "(module new (provide n) (define n 6))");
    assert_eq!(project.news(), "on-tick: reloaded top");
    assert_eq!(project.ok(&["eval", "(+ x 0)"]), "7");
}
