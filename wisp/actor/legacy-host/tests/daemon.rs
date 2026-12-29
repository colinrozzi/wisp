//! The daemon over its socket, driven through the real `theater-repl` binary:
//! per-session actors (`new --manifest`) and a changeable default (`set-default`).

use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output};
use std::time::{Duration, Instant};

const BIN: &str = env!("CARGO_BIN_EXE_theater-repl");

/// A daemon on a free port, brought down (or killed) when dropped.
struct Daemon {
    child: Child,
    port: u16,
}

impl Daemon {
    fn start(work: &Path) -> Self {
        Self::start_with(work, &[])
    }

    /// A daemon with these arguments before `serve` (such as `--config`).
    /// Its HOME is `work`, so a machine's own ~/.config/theater-repl/config.toml
    /// (services, a filesystem root) doesn't change what the test sees.
    fn start_with(work: &Path, args: &[&str]) -> Self {
        let port = std::net::TcpListener::bind("127.0.0.1:0")
            .unwrap()
            .local_addr()
            .unwrap()
            .port();
        let child = Command::new(BIN)
            .args(["-p", &port.to_string()])
            .args(args)
            .arg("serve")
            .current_dir(work)
            .env("HOME", work)
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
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
        self.cli_in(Path::new("."), args)
    }

    fn cli_in(&self, dir: &Path, args: &[&str]) -> Output {
        Command::new(BIN)
            .args(["-p", &self.port.to_string()])
            .args(args)
            .current_dir(dir)
            .output()
            .unwrap()
    }

    /// Run a command that must succeed; its stdout, trimmed.
    fn ok(&self, args: &[&str]) -> String {
        let out = self.cli(args);
        assert!(out.status.success(), "{args:?}: {}", text(&out.stderr));
        text(&out.stdout)
    }

    /// Run a command either way: "ok: <stdout>" or "err: <stderr>".
    fn run(&self, args: &[&str]) -> String {
        let out = self.cli(args);
        if out.status.success() {
            format!("ok: {}", text(&out.stdout))
        } else {
            format!("err: {}", text(&out.stderr))
        }
    }

    /// Run a command that must fail; its stderr.
    fn fails(&self, args: &[&str]) -> String {
        let out = self.cli(args);
        assert!(!out.status.success(), "{args:?} should fail");
        text(&out.stderr)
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

/// A directory holding the Wisp actor's manifest and `wasm` as its package.
fn actor_dir(root: &Path, name: &str, wasm: &[u8]) -> PathBuf {
    let dir = root.join(name);
    std::fs::create_dir_all(&dir).unwrap();
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    std::fs::copy(actor.join("manifest.toml"), dir.join("manifest.toml")).unwrap();
    std::fs::write(dir.join("actor.wasm"), wasm).unwrap();
    dir
}

#[test]
fn sessions_start_from_a_manifest_and_the_default_can_change() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(std::process::id().to_string());
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let wasm = std::fs::read(Path::new(env!("CARGO_MANIFEST_DIR")).join("../actor.wasm")).unwrap();
    let good = actor_dir(&root, "good", &wasm);
    let broken = actor_dir(&root, "broken", b"not wasm");
    let unbuilt = root.join("unbuilt");
    std::fs::create_dir_all(&unbuilt).unwrap();
    std::fs::copy(good.join("manifest.toml"), unbuilt.join("manifest.toml")).unwrap();
    let good_manifest = std::fs::canonicalize(good.join("manifest.toml")).unwrap();
    let good_manifest = good_manifest.to_str().unwrap();

    let daemon = Daemon::start(&root);
    assert!(daemon.ok(&["status"]).contains("default actor: built-in"));

    // Without --manifest, a session runs the daemon's default actor.
    let plain = daemon.ok(&["new", "plain"]);
    assert!(daemon.ok(&["status", &plain]).contains("source: built-in"));

    // With --manifest, that one session runs the named actor. A relative path is
    // resolved against the client's directory, not the daemon's.
    let out = daemon.cli_in(&good, &["new", "custom", "--manifest", "manifest.toml"]);
    assert!(out.status.success(), "{}", text(&out.stderr));
    let custom = text(&out.stdout);
    assert_eq!(daemon.ok(&["eval", &custom, "(+ 40 2)"]), "42");
    assert!(daemon.ok(&["status", &custom]).contains(good_manifest));
    let list = daemon.ok(&["list"]);
    let row = list.lines().find(|l| l.contains("custom")).unwrap();
    // ACTOR stays the 4th word (lib/sessions.wisp relies on it); SOURCE follows.
    let words: Vec<&str> = row.split_whitespace().collect();
    assert_eq!(words[0], custom);
    assert!(words[3].starts_with(&custom));
    assert_eq!(words[4], good_manifest);

    // Bad manifests fail that `new` only.
    assert!(
        daemon
            .fails(&["new", "--manifest", "/no/such/manifest.toml"])
            .contains("no such manifest")
    );
    let unbuilt_manifest = unbuilt.join("manifest.toml");
    assert!(
        daemon
            .fails(&["new", "--manifest", unbuilt_manifest.to_str().unwrap()])
            .contains("reading package")
    );
    assert_eq!(daemon.ok(&["eval", &plain, "(+ 1 1)"]), "2");

    // A broken build is refused as the default; the old default stays.
    let broken_manifest = broken.join("manifest.toml");
    assert!(
        daemon
            .fails(&["set-default", broken_manifest.to_str().unwrap()])
            .contains("default unchanged")
    );
    assert!(daemon.ok(&["status"]).contains("default actor: built-in"));

    // A good one becomes the default for later sessions; earlier ones keep theirs.
    assert!(
        daemon
            .ok(&["set-default", good_manifest])
            .contains(good_manifest)
    );
    let later = daemon.ok(&["new", "later"]);
    assert!(daemon.ok(&["status", &later]).contains(good_manifest));
    assert!(daemon.ok(&["status", &plain]).contains("source: built-in"));

    // --reset goes back to the actor the daemon started with.
    daemon.ok(&["set-default", "--reset"]);
    assert!(daemon.ok(&["status"]).contains("default actor: built-in"));
    daemon.fails(&["set-default"]);
}

/// A pack's bytes travel as 64 KiB pieces, the last one what's left: a session cuts a 1.2 MB
/// file into them and joins them back to the same sha256, at the default step limit (ticket
/// t-fd7df3). A bad slice or part is an error, and the session carries on.
#[test]
fn a_file_is_cut_into_pieces_and_joined_back() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-pieces", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let mut seed: u32 = 2463534242;
    let file: Vec<u8> = (0..1_200_000)
        .map(|_| {
            seed ^= seed << 13;
            seed ^= seed >> 17;
            seed ^= seed << 5;
            seed as u8
        })
        .collect();
    std::fs::write(root.join("pack.bin"), &file).unwrap();
    let sha = |bytes: &[u8]| {
        let hex = wisp_interpreter_actor::health::sha256_hex(bytes);
        format!("ok: {hex}")
    };
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!("[filesystem]\nroot = {:?}\n", root.display().to_string()),
    )
    .unwrap();
    let daemon = Daemon::start_with(&root, &["--config", config.to_str().unwrap()]);
    let s = daemon.ok(&["new", "pieces"]);
    let ask = |source: &str| daemon.run(&["eval", &s, source]);
    ask("(define pack (match (fs-read \"pack.bin\") ((ok b) b) ((err e) (error e))))");
    ask("(define cut (lambda (data from out)
           (let (to (+ from 65536))
             (if (< to (length data)) (cut data to (list-push out (bytes-slice data from to)))
               (list-push out (bytes-slice data from (length data)))))))");
    ask("(define pieces (cut pack 0 (list)))");
    ask("(define joined (bytes-concat pieces))");
    assert_eq!(ask("(length pieces)"), "ok: 19");
    for (n, piece) in file.chunks(65536).enumerate() {
        assert_eq!(ask(&format!("(sha256 (list-get pieces {n}))")), sha(piece));
    }
    assert_eq!(ask("(sha256 joined)"), sha(&file));
    for (source, expected) in [
        (
            "(bytes-slice pack 1200000 1200001)",
            "bytes-slice bounds out of range",
        ),
        (
            "(bytes-concat (list pack 7))",
            "bytes-concat expects a list of list<u8>, but item 1 isn't one",
        ),
    ] {
        let answer = ask(source);
        assert!(answer.contains(expected), "{source}: {answer}");
    }
    assert_eq!(ask("(bytes-concat (list))"), "ok: #<list u8 ()>");
    // Both fit in the smallest step limit there is.
    ask("(step-limit 1000)");
    assert_eq!(
        ask("(length (bytes-concat (cut pack 0 (list))))"),
        "ok: 1200000"
    );
}

/// Packed bytes (what a host byte array decodes to, and what string->bytes
/// gives) are a (list u8) to every list primitive: each one gives the same
/// printed answer on them as on the same bytes built as a typed list with
/// list-push (0157). The byte strings cover empty, one byte, 0x00 and 0xff,
/// and 300 pseudo-random bytes.
#[test]
fn packed_bytes_behave_like_a_typed_list_of_u8() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-packed", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let mut seed: u32 = 2463534242;
    let random: Vec<u8> = (0..300)
        .map(|_| {
            seed ^= seed << 13;
            seed ^= seed >> 17;
            seed ^= seed << 5;
            seed as u8
        })
        .collect();
    let cases: Vec<Vec<u8>> = vec![
        vec![],
        vec![7],
        vec![0, 255, 0, 128, 1],
        b"h\xc3\xa9y".to_vec(),
        random,
    ];
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!("[filesystem]\nroot = {:?}\n", root.display().to_string()),
    )
    .unwrap();
    let daemon = Daemon::start_with(&root, &["--config", config.to_str().unwrap()]);
    let s = daemon.ok(&["new", "packed"]);
    // a typed list from a quoted list of numbers, one list-push at a time
    daemon.ok(&[
        "eval",
        &s,
        "(define mk (lambda (xs acc) (if (null? xs) acc (mk (cdr xs) (list-push acc (car xs))))))",
    ]);
    let exprs = [
        "X",
        "(length X)",
        "(null? X)",
        "(list-len X)",
        "(car X)",
        "(cdr X)",
        "(car (cdr X))",
        "(list-get X 0)",
        "(list-get X 2)",
        "(list-get X -1)",
        "(list-get X 100000)",
        "(list-push X 9)",
        "(bytes->string X)",
        "(bytes-slice X 0 (length X))",
        "(bytes-slice X 0 1)",
        "(bytes-slice X 1 3)",
        "(bytes-concat (list X P X))",
        "(bytes-concat X)",
        "(equal? X X)",
        "(equal? X P)",
        "(equal? X T)",
        "(equal? X (list-push X 1))",
        "(list->vector X)",
        "(sha256 X)",
        "(marshal X)",
        "(unmarshal (marshal X))",
        "(equal? (unmarshal (marshal X)) T)",
        "(begin (define hm (hash-map)) (map-set! hm X 1) (map-get hm P))",
        "(begin (define hm2 (hash-map)) (map-set! hm2 X 1) (map-get hm2 T))",
        "(begin (define hm3 (hash-map)) (map-set! hm3 X 1) (map-count hm3))",
    ];
    for (n, bytes) in cases.iter().enumerate() {
        let file = format!("b{n}.bin");
        std::fs::write(root.join(&file), bytes).unwrap();
        let nums: Vec<String> = bytes.iter().map(|b| b.to_string()).collect();
        // P: packed (read from a file); T: the same bytes as a typed list
        daemon.ok(&[
            "eval",
            &s,
            &format!("(define P (match (fs-read \"{file}\") ((ok b) b) ((err e) e)))"),
        ]);
        daemon.ok(&[
            "eval",
            &s,
            &format!("(define T (mk (quote ({})) (list-new u8)))", nums.join(" ")),
        ]);
        // the comparisons below mean something: both forms are the bytes, and
        // equal, and one map key
        assert_eq!(
            daemon.run(&["eval", &s, "(length P)"]),
            format!("ok: {}", bytes.len())
        );
        assert_eq!(
            daemon.run(&["eval", &s, "(length T)"]),
            format!("ok: {}", bytes.len())
        );
        assert_eq!(daemon.run(&["eval", &s, "(equal? P T)"]), "ok: 1");
        assert_eq!(
            daemon.run(&[
                "eval",
                &s,
                "(begin (define hk (hash-map)) (map-set! hk P 1) (map-get hk T))"
            ]),
            "ok: (some 1)",
            "a map keyed by the packed bytes finds the typed list"
        );
        for e in exprs {
            let on = |x: &str| {
                let form = e.replace('X', x);
                daemon.run(&["eval", &s, &form])
            };
            let (packed, typed) = (on("P"), on("T"));
            assert_eq!(packed, typed, "case {n} ({} bytes): {e}", bytes.len());
        }
    }
}

/// `fs-read-text` takes a file's bytes as one string, and `fs-read` as packed
/// bytes, never as a list of boxed bytes: reading 4 MB grows the session's wasm
/// memory by a few times that, not by about 47 times (0157). The memory is theater's GetActorUsage, as inspect
/// shows it.
#[test]
fn fs_read_text_holds_a_big_file_as_one_string() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-bigtext", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let text: String = (0..4 * 1024 * 1024)
        .map(|i| (b'a' + (i % 26) as u8) as char)
        .collect();
    std::fs::write(root.join("big.txt"), &text).unwrap();
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!("[filesystem]\nroot = {:?}\n", root.display().to_string()),
    )
    .unwrap();

    let daemon = Daemon::start_with(&root, &["--config", config.to_str().unwrap()]);
    let s = daemon.ok(&["new", "reader"]);
    assert_eq!(
        daemon.ok(&[
            "eval",
            &s,
            "(match (fs-read-text \"big.txt\") ((ok t) (string-len t)) ((err e) e))"
        ]),
        (4 * 1024 * 1024).to_string()
    );
    let shown = daemon.ok(&["inspect", &s]);
    let mem = shown
        .lines()
        .find_map(|l| l.trim().strip_prefix("usage:"))
        .and_then(|u| u.split_whitespace().next())
        .expect(&shown)
        .to_string();
    let mib: f64 = match mem.strip_suffix('M') {
        Some(m) => m.parse().unwrap(),
        None => 0.0, // K or B: well under the bound
    };
    assert!(
        mib < 32.0,
        "4 MB read as text took the session to {mem} of wasm memory\n{shown}"
    );

    // and fs-read: the bytes arrive packed, not as a boxed value per byte
    let r = daemon.ok(&["new", "rawreader"]);
    assert_eq!(
        daemon.ok(&[
            "eval",
            &r,
            "(match (fs-read \"big.txt\") ((ok b) (length b)) ((err e) e))"
        ]),
        (4 * 1024 * 1024).to_string()
    );
    let shown = daemon.ok(&["inspect", &r]);
    let mem = shown
        .lines()
        .find_map(|l| l.trim().strip_prefix("usage:"))
        .and_then(|u| u.split_whitespace().next())
        .expect(&shown)
        .to_string();
    let mib: f64 = mem.strip_suffix('M').map_or(0.0, |m| m.parse().unwrap());
    assert!(
        mib < 32.0,
        "4 MB read as bytes took the session to {mem} of wasm memory\n{shown}"
    );
}

/// `inspect` shows every actor: a session's spawned interpreter as a session
/// with that session as its parent, and an actor that isn't wisp in a table
/// of its own, which `inspect ID` and `chain-tail` also reach.
#[test]
fn inspect_shows_every_actor_and_its_parent() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-every", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let here = Path::new(env!("CARGO_MANIFEST_DIR"));
    // spawn-actor does not resolve a relative `package`, so name it absolutely.
    let package = std::fs::canonicalize(here.join("../actor.wasm")).unwrap();
    let manifest = std::fs::read_to_string(here.join("../manifest.toml"))
        .unwrap()
        .replace(
            "package = \"./actor.wasm\"",
            &format!("package = \"{}\"", package.display()),
        )
        .replace("name = \"wisp-interpreter\"", "name = \"child\"");
    std::fs::write(root.join("child.toml"), manifest).unwrap();
    let hello = std::fs::canonicalize(here.join("tests/fixtures/not-wisp.wasm")).unwrap();
    std::fs::write(
        root.join("hello.toml"),
        format!(
            "name = \"hello\"\nversion = \"0.1.0\"\npackage = \"{}\"\n",
            hello.display()
        ),
    )
    .unwrap();

    let daemon = Daemon::start(&root);
    let host = daemon.ok(&["new", "host"]);
    for m in ["child.toml", "hello.toml"] {
        let spawned = daemon.ok(&[
            "eval",
            &host,
            &format!("(spawn-actor \"{}\")", root.join(m).display()),
        ]);
        assert!(!spawned.contains("error"), "{spawned}");
    }

    let all = daemon.ok(&["inspect"]);
    let row = |name: &str| -> Vec<String> {
        all.lines()
            .find(|l| l.split_whitespace().nth(1) == Some(name))
            .expect(&all)
            .split_whitespace()
            .map(String::from)
            .collect()
    };
    // a session: ID NAME AGE CALLS IN OUT ERRORS TIMERS SOCKETS FILES MEM TIME PARENT BUSY
    let child = row("child");
    assert_eq!(child[12], host, "{all}");
    assert_ne!(child[2], "-", "the child's age comes from its birth: {all}");
    assert_eq!(row("host")[12], "-", "{all}");
    // MEM and TIME come from theater's GetActorUsage: wasm memory is whole 64 KiB pages
    assert!(
        child[10].ends_with('K') || child[10].ends_with('M'),
        "{all}"
    );
    assert!(child[11].ends_with('s'), "{all}");
    // not wisp: ID NAME AGE CALLS IN OUT ERRORS MEM TIME PARENT BUSY
    assert!(all.contains("\n\n1 other actor(s), not wisp\n"), "{all}");
    let other = row("hello");
    assert_eq!(other[9], host, "{all}");
    assert!(!all.contains("keepalive"), "{all}");

    let shown = daemon.ok(&["inspect", "hello"]);
    for line in [
        "kind:     not wisp",
        &format!("parent:   {host}"),
        "heap:     - (not wisp)",
        "of linear memory, ",
    ] {
        assert!(shown.contains(line), "{line:?} not in\n{shown}");
    }
    assert!(daemon.ok(&["inspect", "child"]).contains("kind:     wisp"));
    daemon.ok(&["chain-tail", "hello"]);
}

/// An interpreter the daemon did not make (here, `spawn-actor` inside a session)
/// is a session like any other: `list` shows it, and `eval`/`read`/`status`/`stop`
/// reach it by full id, id prefix, or name. The runtime is the directory.
#[test]
fn every_interpreter_in_the_runtime_is_a_session() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-any", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    // spawn-actor does not resolve a relative `package`, so name it absolutely.
    let package = std::fs::canonicalize(actor.join("actor.wasm")).unwrap();
    let manifest = std::fs::read_to_string(actor.join("manifest.toml"))
        .unwrap()
        .replace(
            "package = \"./actor.wasm\"",
            &format!("package = \"{}\"", package.display()),
        )
        .replace("name = \"wisp-interpreter\"", "name = \"spawned\"");
    let manifest_path = root.join("spawned.toml");
    std::fs::write(&manifest_path, manifest).unwrap();

    let daemon = Daemon::start(&root);
    let host = daemon.ok(&["new", "host"]);
    let spawned = daemon.ok(&[
        "eval",
        &host,
        &format!("(spawn-actor \"{}\")", manifest_path.display()),
    ]);
    assert!(!spawned.contains("error"), "{spawned}");

    // `list` finds it through the runtime; the daemon knows no age or source for it.
    let list = daemon.ok(&["list"]);
    let row = list.lines().find(|l| l.contains(" spawned ")).expect(&list);
    let words: Vec<&str> = row.split_whitespace().collect();
    assert_eq!(&words[2..3], ["-"]);
    let (short, full) = (words[0].to_string(), words[3].to_string());
    assert!(
        full.starts_with(&short) && spawned.contains(&full),
        "{spawned}"
    );
    assert!(list.lines().any(|l| l.starts_with(&host)));

    // Definitions live in the actor, whichever way it is named.
    daemon.ok(&["eval", "spawned", "(define y 5)"]);
    assert_eq!(daemon.ok(&["eval", &full, "(+ y 1)"]), "6");
    assert_eq!(daemon.ok(&["eval", &short, "y"]), "5");
    // Its trigger firings are buffered in the actor itself, so `read` (which
    // evaluates (poll-events) in it) drains them like any session's.
    assert_eq!(daemon.ok(&["read", "spawned"]), "");
    daemon.ok(&[
        "eval",
        "spawned",
        "(define on-tick (lambda (n) (string-append \"fired: \" n)))",
    ]);
    daemon.ok(&["eval", "spawned", "(set-interval \"beat\" 100)"]);
    let deadline = Instant::now() + Duration::from_secs(20);
    loop {
        let events = daemon.ok(&["read", &short]);
        if events.contains("fired: ") {
            break;
        }
        assert!(Instant::now() < deadline, "no tick read: {events}");
        std::thread::sleep(Duration::from_millis(200));
    }
    let status = daemon.ok(&["status", "spawned"]);
    assert!(
        status.contains(&full) && status.contains("source: -"),
        "{status}"
    );
    assert!(daemon.ok(&["status"]).contains("2 session(s)"));

    // Names are addresses now: `new` refuses a taken one, and a shared one is an error.
    assert!(daemon.fails(&["new", "spawned"]).contains("already exists"));
    let unnamed = daemon.ok(&["new"]);
    let again = daemon.ok(&["new"]);
    assert!(
        daemon
            .fails(&["eval", "wisp-interpreter", "1"])
            .contains("spawn-actor names an actor after its manifest")
    );
    assert_eq!(daemon.ok(&["eval", &again, "1"]), "1");
    assert!(
        daemon
            .fails(&["eval", "nobody", "1"])
            .contains("no such session")
    );

    // `stop` ends it in the runtime, so every view of it is gone.
    daemon.ok(&["stop", "spawned"]);
    assert!(!daemon.ok(&["list"]).contains(&full));
    assert!(
        daemon
            .fails(&["eval", &full, "y"])
            .contains("no such session")
    );
    daemon.ok(&["stop", &unnamed]);
    assert_eq!(daemon.ok(&["eval", "wisp-interpreter", "2"]), "2");
}

/// A host result prints as (ok "hi"), without its type labels, in the default
/// output and in --literal, and what prints evaluates to the same text again.
#[test]
fn host_results_print_without_type_labels() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-plain-results", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!("[filesystem]\nroot = {:?}\n", root.display().to_string()),
    )
    .unwrap();

    let daemon = Daemon::start_with(&root, &["--config", config.to_str().unwrap()]);
    daemon.ok(&["new", "s"]);
    for (form, printed) in [
        ("(fs-write \"a.txt\" \"hi\")", "(ok ())"),
        ("(fs-read-text \"a.txt\")", "(ok \"hi\")"),
        ("(string->s32 \"7\")", "(some 7)"),
        ("(string->s32 \"x\")", "(none)"),
    ] {
        for source in [form, printed] {
            assert_eq!(daemon.ok(&["eval", "s", source]), printed);
            assert_eq!(daemon.ok(&["eval", "--literal", "s", source]), printed);
        }
    }
}

#[test]
fn inspect_reports_from_the_daemon_even_while_the_session_is_busy() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-inspect", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let module = "(module m (provide x) (define x 1))";
    std::fs::write(root.join("m.wisp"), module).unwrap();
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!("[filesystem]\nroot = {:?}\n", root.display().to_string()),
    )
    .unwrap();

    let daemon = Daemon::start_with(&root, &["--config", config.to_str().unwrap()]);
    daemon.ok(&["new", "a"]);
    daemon.ok(&["new", "b"]);
    let list = daemon.ok(&["list"]);
    let b = list
        .lines()
        .find(|l| l.split_whitespace().nth(1) == Some("b"))
        .and_then(|l| l.split_whitespace().nth(3))
        .expect(&list)
        .to_string();
    daemon.ok(&[
        "eval",
        "b",
        "(begin (msg-register) (define on-message (lambda (e) (car (list)))) \
         (set-interval \"beat\" 100000) (require m \"m.wisp\"))",
    ]);
    for _ in 0..2 {
        daemon.ok(&["eval", "a", &format!("(msg-send \"{b}\" \"hi\")")]);
    }
    daemon.fails(&["eval", "b", "(car (list))"]);

    // Two failed handler calls and the failed evaluation; the file's hash is
    // that of the text read.
    let sha = wisp_interpreter_actor::health::sha256_hex(module.as_bytes());
    let deadline = Instant::now() + Duration::from_secs(20);
    let shown = loop {
        let shown = daemon.ok(&["inspect", "b"]);
        if shown.contains("errors:   3,") {
            break shown;
        }
        assert!(Instant::now() < deadline, "{shown}");
        std::thread::sleep(Duration::from_millis(200));
    };
    for line in [
        "busy:     no",
        "messages: in 2/min (2 total), out 0/min (0 total)",
        "error: car/cdr expects a nonempty list",
        "timers:   1 (beat)",
        "steps:    most ",
        &format!("m.wisp  sha256 {sha}  {} bytes", module.len()),
    ] {
        assert!(shown.contains(line), "{line:?} not in\n{shown}");
    }
    assert!(daemon.ok(&["inspect", "a"]).contains("out 2/min (2 total)"));
    let all = daemon.ok(&["inspect"]);
    assert!(all.lines().count() == 4 && all.contains(" b "), "{all}");

    // A long evaluation: the daemon still answers, and names the call.
    daemon.ok(&[
        "eval",
        "b",
        "(begin (step-limit 20000000) (define f (lambda (n) (if (= n 0) 0 (f (- n 1))))))",
    ]);
    let mut long = Command::new(BIN)
        .args(["-p", &daemon.port.to_string(), "eval", "b", "(f 3000000)"])
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .spawn()
        .unwrap();
    let deadline = Instant::now() + Duration::from_secs(20);
    loop {
        let shown = daemon.ok(&["inspect", "b"]);
        if shown.contains("in theater:simple/wisp.evaluate") {
            assert!(shown.contains("heap:     busy"), "{shown}");
            break;
        }
        assert!(Instant::now() < deadline, "never busy: {shown}");
        std::thread::sleep(Duration::from_millis(100));
    }
    long.wait().unwrap();
    let _ = std::fs::remove_dir_all(&root);
}

#[test]
fn chain_tail_shows_host_calls_without_their_bytes() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-tail", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    std::fs::write(root.join("m.wisp"), "(module m (provide x) (define x 1))").unwrap();
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!("[filesystem]\nroot = {:?}\n", root.display().to_string()),
    )
    .unwrap();

    let daemon = Daemon::start_with(&root, &["--config", config.to_str().unwrap()]);
    daemon.ok(&["new", "b"]);
    daemon.ok(&[
        "eval",
        "b",
        "(begin (set-interval \"beat\" 100000) (fs-read-text \"m.wisp\") \
         (fs-read-text \"nope.txt\") (msg-send (self) \"secret\"))",
    ]);
    let all = daemon.ok(&["chain-tail", "b"]);
    for line in [
        "theater:simple/timer/set-interval(\"beat\", 100000) -> ok(\"beat\")",
        "theater:simple/filesystem/read-file(\"m.wisp\") -> ok(<35 bytes>)",
        "<6 bytes>",
    ] {
        assert!(all.contains(line), "{line:?} not in\n{all}");
    }
    assert!(
        !all.contains("secret") && !all.contains("module m"),
        "{all}"
    );
    let fs = daemon.ok(&["chain-tail", "b", "--kind", "fs", "-n", "1"]);
    assert_eq!(fs.lines().count(), 1, "{fs}");
    assert!(fs.contains("read-file(\"nope.txt\") -> err("), "{fs}");
    assert!(
        daemon
            .fails(&["chain-tail", "b", "--kind", "bogus"])
            .contains("one of all")
    );
    let _ = std::fs::remove_dir_all(&root);
}

/// One JSON request line to `port`, and the answer's `ok` and `text`.
fn ask(port: u16, request: &str) -> (bool, String) {
    use std::io::{BufRead, Write};
    let mut stream = std::net::TcpStream::connect(("127.0.0.1", port)).unwrap();
    stream.write_all(format!("{request}\n").as_bytes()).unwrap();
    let mut line = String::new();
    std::io::BufReader::new(stream)
        .read_line(&mut line)
        .unwrap();
    let answer: serde_json::Value = serde_json::from_str(&line).expect(&line);
    (
        answer["ok"].as_bool().unwrap_or(false),
        answer["text"].as_str().unwrap_or("").to_string(),
    )
}

#[test]
fn the_inspect_port_answers_only_what_reports() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-inspect-port", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let port = std::net::TcpListener::bind("127.0.0.1:0")
        .unwrap()
        .local_addr()
        .unwrap()
        .port();
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!(
            "[filesystem]\nroot = {:?}\n[inspect]\nport = {port}\n",
            root.display().to_string()
        ),
    )
    .unwrap();

    let daemon = Daemon::start_with(&root, &["--config", config.to_str().unwrap()]);
    daemon.ok(&["new", "b"]);
    let deadline = Instant::now() + Duration::from_secs(20);
    while std::net::TcpStream::connect(("127.0.0.1", port)).is_err() {
        assert!(Instant::now() < deadline, "no inspect port");
        std::thread::sleep(Duration::from_millis(100));
    }

    let (ok, text) = ask(port, r#"{"op":"inspect"}"#);
    assert!(ok && text.contains(" b "), "{text}");
    let (ok, text) = ask(port, r#"{"op":"inspect","id":"b"}"#);
    assert!(ok && text.contains("name:     b"), "{text}");
    assert!(ask(port, r#"{"op":"chain-tail","id":"b","n":5}"#).0);
    assert!(ask(port, r#"{"op":"list"}"#).0);
    for refused in [
        r#"{"op":"eval","id":"b","form":"(define x 1)"}"#,
        r#"{"op":"new","name":"c"}"#,
        r#"{"op":"stop","id":"b"}"#,
        r#"{"op":"shutdown"}"#,
        r#"{}"#,
    ] {
        let (ok, text) = ask(port, refused);
        assert!(!ok && text.contains("only answers"), "{refused}: {text}");
    }
    // Nothing above happened: b is still there, x undefined, the daemon up.
    assert!(daemon.ok(&["list"]).contains(" b "));
    assert!(!daemon.ok(&["list"]).contains(" c "));
    assert!(daemon.fails(&["eval", "b", "x"]).contains("x"));
    let _ = std::fs::remove_dir_all(&root);
}

/// A spawned interpreter whose manifest's initial_state is "start PATH\nreport
/// ID" runs PATH (under its fs root) after init, then tells ID "start ready
/// SELF" or "start failed SELF REASON"; a malformed initial_state fails the
/// spawn, naming why (0156, the root supervisor).
#[test]
fn a_spawned_interpreter_runs_its_start_file_and_reports() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-start", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(root.join("svc")).unwrap();
    std::fs::write(root.join("svc/good.wisp"), "(define started 42)\n").unwrap();
    std::fs::write(root.join("svc/bad.wisp"), "(no-such-function 1)\n").unwrap();
    // a start file's ./ require names a file next to it (0290)
    std::fs::write(
        root.join("svc/rel.wisp"),
        "(require helper \"./helper.wisp\")\n(define got (help))\n",
    )
    .unwrap();
    std::fs::write(
        root.join("svc/helper.wisp"),
        "(module helper (provide help) (define help (lambda () \"beside it\")))\n",
    )
    .unwrap();
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!("[filesystem]\nroot = {:?}\n", root.display().to_string()),
    )
    .unwrap();
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let package = std::fs::canonicalize(actor.join("actor.wasm")).unwrap();
    let stock = std::fs::read_to_string(actor.join("manifest.toml"))
        .unwrap()
        .replace(
            "package = \"./actor.wasm\"",
            &format!("package = \"{}\"", package.display()),
        );
    // a manifest named `name` whose initial_state is `state` (a TOML basic string)
    let manifest = |name: &str, state: &str| {
        let path = root.join(format!("{name}.toml"));
        let text = stock.replace(
            "name = \"wisp-interpreter\"",
            &format!("name = \"{name}\"\ninitial_state = \"{state}\""),
        );
        std::fs::write(&path, text).unwrap();
        path
    };

    let daemon = Daemon::start_with(&root, &["--config", config.to_str().unwrap()]);
    let host = daemon.ok(&["new", "host"]);
    daemon.ok(&["eval", &host, "(msg-register)"]);
    daemon.ok(&[
        "eval",
        &host,
        "(define on-message (lambda (e) (bytes->string (car e))))",
    ]);
    let me = daemon
        .ok(&["eval", &host, "(self)"])
        .trim_matches('"')
        .to_string();
    let spawn = |name: &str, state: &str| {
        daemon.run(&[
            "eval",
            &host,
            &format!("(spawn-actor \"{}\")", manifest(name, state).display()),
        ])
    };
    // the host's firings until one holds `want`
    let wait_for = |want: &str| {
        let deadline = Instant::now() + Duration::from_secs(20);
        let mut seen = String::new();
        loop {
            seen.push_str(&daemon.ok(&["read", &host]));
            if seen.contains(want) {
                return seen;
            }
            assert!(Instant::now() < deadline, "no {want:?} in: {seen}");
            std::thread::sleep(Duration::from_millis(200));
        }
    };

    // a good start file: spawn returns at once, the file runs, the child reports ready
    let good = spawn("good", &format!("start svc/good.wisp\\nreport {me}\\n"));
    assert!(!good.contains("error"), "{good}");
    let seen = wait_for("start ready ");
    assert!(
        good.contains(
            seen.split("start ready ")
                .nth(1)
                .unwrap()
                .split_whitespace()
                .next()
                .unwrap()
                .trim_matches('"')
        ),
        "{good} / {seen}"
    );
    assert_eq!(daemon.ok(&["eval", "good", "started"]), "42");
    let rel = spawn("rel", &format!("start svc/rel.wisp\\nreport {me}"));
    assert!(!rel.contains("error"), "{rel}");
    wait_for("start ready ");
    let deadline = Instant::now() + Duration::from_secs(20);
    loop {
        let out = daemon.cli(&["eval", "rel", "got"]);
        if out.status.success() {
            assert_eq!(text(&out.stdout), "beside it");
            break;
        }
        assert!(Instant::now() < deadline, "rel: {}", text(&out.stderr));
        std::thread::sleep(Duration::from_millis(200));
    }

    // a start file that fails, and one that isn't there: each reports failed, with why
    let bad = spawn("bad", &format!("start svc/bad.wisp\\nreport {me}"));
    assert!(!bad.contains("error"), "{bad}");
    assert!(wait_for("start failed ").contains("no-such-function"));
    let gone = spawn("gone", &format!("start svc/none.wisp\\nreport {me}"));
    assert!(!gone.contains("error"), "{gone}");
    assert!(wait_for("cannot read").contains("svc/none.wisp"));

    // with a token on the report line, the report carries it after the id
    let token = "0123456789abcdef0123456789abcdef";
    let tok = spawn("tok", &format!("start svc/good.wisp\\nreport {me} {token}"));
    assert!(!tok.contains("error"), "{tok}");
    let seen = wait_for(token);
    assert!(
        seen.lines()
            .any(|l| l.contains("start ready ") && l.trim_end_matches('"').ends_with(token)),
        "{seen}"
    );

    // anything malformed fails the spawn itself, naming why (lux's rules)
    for (name, state, why) in [
        (
            "shorttoken",
            format!("start svc/good.wisp\\nreport {me} abc123"),
            "report token",
        ),
        (
            "hextoken",
            format!("start svc/good.wisp\\nreport {me} 0123456789ABCDEF0123"),
            "report token",
        ),
        ("up", format!("start ../x.wisp\\nreport {me}"), "'..' part"),
        (
            "abs",
            format!("start /etc/x.wisp\\nreport {me}"),
            "relative",
        ),
        (
            "dot",
            format!("start svc/./x.wisp\\nreport {me}"),
            "'.' part",
        ),
        (
            "empty",
            format!("start svc//x.wisp\\nreport {me}"),
            "empty part",
        ),
        (
            "verb",
            format!("run svc/good.wisp\\nreport {me}"),
            "start PATH",
        ),
        // report is optional since 0290, but any other line must be an arg
        (
            "junk",
            "start svc/good.wisp\\nother".to_string(),
            "arg KEY VALUE",
        ),
        (
            "latereport",
            format!("start svc/good.wisp\\narg a b\\nreport {me}"),
            "arg KEY VALUE",
        ),
        (
            "badid",
            "start svc/good.wisp\\nreport ZZ".to_string(),
            "report id",
        ),
        (
            "extra",
            format!("start svc/good.wisp\\nreport {me}\\nmore"),
            "arg KEY VALUE",
        ),
    ] {
        let out = spawn(name, &state);
        assert!(
            out.contains("error") || out.contains("err"),
            "{name}: {out}"
        );
        assert!(out.contains(why), "{name}: {out}");
    }
    let _ = std::fs::remove_dir_all(&root);
}

/// Requests into REPL sessions (0277): on-request's answer (a string or bytes)
/// is the reply. With no on-request, a handler that fails, or another kind of
/// answer, the requester gets an error saying why, and the session keeps running
/// (0279): before 0277, a session had no handle-request export and a request
/// stopped it.
#[test]
fn a_request_reaches_on_request_and_never_stops_the_session() {
    let root = std::env::temp_dir().join(format!("wisp-request-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let daemon = Daemon::start(&root);
    for name in ["a", "b", "c"] {
        daemon.ok(&["new", name]);
    }
    let list = daemon.ok(&["list"]);
    let actor = |name: &str| {
        list.lines()
            .find(|l| l.split_whitespace().nth(1) == Some(name))
            .and_then(|l| l.split_whitespace().nth(3))
            .expect(&list)
            .to_string()
    };
    let (b, c) = (actor("b"), actor("c"));
    daemon.ok(&["eval", "b", "(msg-register)"]);
    daemon.ok(&["eval", "c", "(msg-register)"]);
    let ask = |to: &str| {
        daemon.ok(&[
            "eval",
            "a",
            &format!("(match (msg-request \"{to}\" \"hi\") ((ok b) (bytes->string b)) ((err e) (string-append \"err \" e)))"),
        ])
    };

    daemon.ok(&[
        "eval",
        "b",
        "(define on-request (lambda (e) (string-append \"got \" (bytes->string (list-get e 1)))))",
    ]);
    assert_eq!(ask(&b), "got hi");
    // the request's bytes, answered as they came
    daemon.ok(&[
        "eval",
        "b",
        "(define on-request (lambda (e) (list-get e 1)))",
    ]);
    assert_eq!(ask(&b), "hi");
    // a handler that fails: its error, and b keeps running
    daemon.ok(&["eval", "b", "(define on-request (lambda (e) (car 5)))"]);
    let failed = ask(&b);
    assert!(
        failed.starts_with("err ") && failed.contains("car"),
        "{failed}"
    );
    assert_eq!(daemon.ok(&["eval", "b", "(+ 1 2)"]), "3");
    // an answer that isn't a string or bytes
    daemon.ok(&["eval", "b", "(define on-request (lambda (e) 42))"]);
    assert_eq!(ask(&b), "err on-request answered 42, not a string or bytes");
    // no on-request at all
    assert_eq!(ask(&c), "err no on-request handler");
    assert_eq!(daemon.ok(&["eval", "c", "(+ 1 2)"]), "3");
    let _ = std::fs::remove_dir_all(&root);
}

/// (panic reason) stops the session that calls it (0279): the call returns,
/// then Theater stops the actor, and the daemon records it as panicked.
#[test]
fn panic_stops_the_session() {
    let root = std::env::temp_dir().join(format!("wisp-panic-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let daemon = Daemon::start(&root);
    daemon.ok(&["new", "p"]);
    let wrong = daemon.cli(&["eval", "p", "(panic 5)"]);
    let wrong = text(&wrong.stderr) + &text(&wrong.stdout);
    assert!(wrong.contains("panic expects a reason string"), "{wrong}");
    daemon.cli(&["eval", "p", "(panic \"on purpose\")"]);
    let deadline = Instant::now() + Duration::from_secs(20);
    while daemon.cli(&["eval", "p", "(+ 1 2)"]).status.success() {
        assert!(Instant::now() < deadline, "p still answers after panic");
        std::thread::sleep(Duration::from_millis(200));
    }
    let _ = std::fs::remove_dir_all(&root);
}

/// A trap ends the session: the client that hit it is told so in one line, the name
/// is free again, and the daemon's other sessions carry on.
#[test]
fn a_trap_ends_the_session_and_the_client_says_so() {
    let root = std::env::temp_dir().join(format!("wisp-trap-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let daemon = Daemon::start(&root);
    daemon.ok(&["new", "t"]);
    daemon.ok(&["new", "other"]);
    daemon.ok(&["eval", "t", "(define precious 42)"]);
    // Lists nested too deep for the wasm stack to free them (see trap.rs).
    let trap = "(define wrap (lambda (x n) (if (= n 0) x (wrap (list x) (- n 1))))) (begin (wrap 1 1000000) 1)";
    let said = daemon.fails(&["eval", "t", trap]);
    assert!(
        said.starts_with("error: session ended: the interpreter trapped") && !said.contains('\n'),
        "{said}"
    );
    let deadline = Instant::now() + Duration::from_secs(20);
    while daemon.fails(&["eval", "t", "precious"]) != "no such session: t" {
        assert!(Instant::now() < deadline, "t is still listed");
        std::thread::sleep(Duration::from_millis(200));
    }
    assert_eq!(daemon.ok(&["eval", "other", "(+ 1 2)"]), "3");
    daemon.ok(&["new", "t"]);
    assert_eq!(daemon.ok(&["eval", "t", "(+ 1 2)"]), "3");
    let _ = std::fs::remove_dir_all(&root);
}

/// A bundled package (0290): the actor with its sources built into its wasm. Its
/// start file and every module it requires come from the package, never the
/// disk, so a file at the same path under the fs root doesn't shadow one, and a
/// source outside the package is refused. The manifest's `arg` lines reach the
/// start file through (start-arg KEY), with no report line needed; a bad arg
/// line fails the spawn.
#[test]
fn a_bundled_package_runs_from_its_own_sources_only() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-bundle", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(root.join("app")).unwrap();
    // on disk, at the paths the package uses: neither may be read
    std::fs::write(
        root.join("app/lib.wisp"),
        "(module lib (provide hello) (define hello (lambda () \"from disk\")))\n",
    )
    .unwrap();
    std::fs::write(
        root.join("app/other.wisp"),
        "(module other (provide x) (define x 1))\n",
    )
    .unwrap();
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!("[filesystem]\nroot = {:?}\n", root.display().to_string()),
    )
    .unwrap();

    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let mut sources = wisp_interpreter_actor::bundle::std_built_in();
    sources.insert(
        "app/node.wisp".into(),
        "(require lib \"./lib.wisp\")\n\
         (require list \"std/list.wisp\")\n\
         (define booted (string-append (hello) \" \" (start-arg \"store\")))\n"
            .into(),
    );
    sources.insert(
        "app/lib.wisp".into(),
        "(module lib (provide hello) (define hello (lambda () \"from the package\")))\n".into(),
    );
    // as `theater-repl bundle` builds it: against the actor sources in the binary
    let package = wisp_interpreter_actor::bundle::build_built_in(
        &sources,
        &root.join("pkg"),
        &wisp_interpreter_actor::bundle::Shape::whole(),
    )
    .unwrap();
    let stock = std::fs::read_to_string(actor.join("manifest.toml"))
        .unwrap()
        .replace(
            "package = \"./actor.wasm\"",
            &format!("package = \"{}\"", package.display()),
        );
    let manifest = |name: &str, state: &str| {
        let path = root.join(format!("{name}.toml"));
        let text = stock.replace(
            "name = \"wisp-interpreter\"",
            &format!("name = \"{name}\"\ninitial_state = \"{state}\""),
        );
        std::fs::write(&path, text).unwrap();
        path
    };

    let daemon = Daemon::start_with(&root, &["--config", config.to_str().unwrap()]);
    daemon.ok(&["new", "host"]);
    let spawn = |name: &str, state: &str| {
        daemon.run(&[
            "eval",
            "host",
            &format!("(spawn-actor \"{}\")", manifest(name, state).display()),
        ])
    };

    let spawned = spawn("bundled", "start app/node.wisp\\narg store test-store");
    assert!(!spawned.contains("error"), "{spawned}");
    let deadline = Instant::now() + Duration::from_secs(20);
    let booted = loop {
        let out = daemon.cli(&["eval", "bundled", "booted"]);
        if out.status.success() {
            break text(&out.stdout);
        }
        assert!(
            Instant::now() < deadline,
            "the start file never ran: {}",
            text(&out.stderr)
        );
        std::thread::sleep(Duration::from_millis(200));
    };
    assert_eq!(booted, "from the package test-store");
    // a session started from the same manifest by `new --manifest` gets it too:
    // the daemon's own spawn gives the manifest's initial_state (0290)
    daemon.ok(&[
        "new",
        "bynew",
        "--manifest",
        manifest("bynew", "start app/node.wisp\\narg store from-new")
            .to_str()
            .unwrap(),
    ]);
    let deadline = Instant::now() + Duration::from_secs(20);
    loop {
        let out = daemon.cli(&["eval", "bynew", "booted"]);
        if out.status.success() {
            assert_eq!(text(&out.stdout), "from the package from-new");
            break;
        }
        assert!(
            Instant::now() < deadline,
            "new --manifest: {}",
            text(&out.stderr)
        );
        std::thread::sleep(Duration::from_millis(200));
    }
    // a source the package doesn't hold is refused, though it's on disk
    let other = daemon.run(&["eval", "bundled", "(require other \"app/other.wisp\")"]);
    assert!(other.contains("not in this package"), "{other}");

    // a malformed arg line fails the spawn, naming why
    let bad = spawn("badarg", "start app/node.wisp\\narg Store x");
    assert!(bad.contains("arg key"), "{bad}");
    let _ = std::fs::remove_dir_all(&root);
}

/// A raw string holds a manifest, and a program for the actor it starts, as they are
/// (t-898007).
#[test]
fn a_raw_string_holds_a_manifest_and_a_program() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-raw-string", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let daemon = Daemon::start(&root);
    daemon.ok(&["new", "s"]);
    daemon.ok(&[
        "eval",
        "s",
        r###"(define child (match (spawn-actor #"inline:
name = "child"
version = "0.1.0"
package = "built-in"
[[handler]]
type = "runtime"
[[handler]]
type = "rpc"
"#) ((ok id) id) ((err e) (error e))))"###,
    ]);
    let out = daemon.ok(&[
        "eval",
        "s",
        r####"(call child "theater:simple/wisp.evaluate" ##"(string-append #"{"a": "\n"}"# "!")"##)"####,
    ]);
    // the string the child printed, printed again
    assert_eq!(out, r#"(ok "\"{\\\"a\\\": \\\"\\\\n\\\"}!\"")"#);
    let out = daemon.cli(&["eval", "s", "(log\n #\"never closed\")"]);
    let error = format!("{}{}", text(&out.stdout), text(&out.stderr));
    assert!(
        error.contains("line 2, column 2: unterminated raw string"),
        "{error}"
    );
    let _ = std::fs::remove_dir_all(&root);
}

/// `spawn-actor` of a manifest's text without `inline:` says so, and `error-text` makes one
/// helper serve its error, a file's and a call's (t-b9d779).
#[test]
fn a_manifest_as_text_needs_inline_and_the_error_says_so() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-spawn-error", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let daemon = Daemon::start(&root);
    daemon.ok(&["new", "s"]);
    let said = |source: &str| {
        let out = daemon.cli(&["eval", "s", source]);
        format!("{}{}", text(&out.stdout), text(&out.stderr))
    };
    let hint = "a manifest given as text starts with inline:";
    let manifest = r#"name = \"x\"\nversion = \"0.1.0\"\n"#;
    let out = said(&format!("(spawn-actor \"{manifest}\")"));
    assert!(
        out.contains("spawn-failed") && out.contains("bad-manifest") && out.contains(hint),
        "{out}"
    );
    // A path that isn't there is only that, and text with the prefix is read as a manifest.
    let out = said("(spawn-actor \"/no/such.toml\")");
    assert!(out.contains("No such file") && !out.contains(hint), "{out}");
    let out = said(&format!("(spawn-actor \"inline:{manifest}\")"));
    assert!(
        out.contains("bad-manifest") && !out.contains("No such file") && !out.contains(hint),
        "{out}"
    );

    said(
        r#"(define need (lambda (doing r) (match r ((ok v) v) ((err e) (error (string-append doing ": " (error-text e)))))))"#,
    );
    for (source, expected) in [
        (
            r#"(need "starting" (spawn-actor "/no/such.toml"))"#,
            "starting: spawn-failed: bad-manifest: failed to load manifest: ",
        ),
        (
            r#"(need "keeping" (fs-append "no/such/dir" "x"))"#,
            "keeping: not-found: no/such/dir: ",
        ),
        (r#"(need "asking" (call "nobody" "f"))"#, "asking: "),
    ] {
        let out = said(source);
        assert!(out.contains(expected), "{source}: {out}");
    }
}

/// 0292 (lux), and theater:simple/keys (0305): a child's keys are its own block's,
/// never its spawner's. A child whose manifest says keys = [] can't sign with its
/// spawner's key, whatever the manifest's package line says: with one (a path or
/// "built-in") its sign is refused, and without one the spawn itself is refused.
/// A child with no keys block has no keys either (wisp-crypto let it inherit the
/// spawner's: the 12-05 hole). The control, granted keys = ["k1"], signs, so the
/// probe can sign when allowed.
#[test]
fn a_childs_explicit_keys_always_win() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-child-keys", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(root.join("fs")).unwrap();
    std::fs::create_dir_all(root.join("keys")).unwrap();
    std::fs::write(
        root.join("fs/probe.wisp"),
        "(define r (match (sign \"k1\" \"abc\") ((ok s) \"signed\") ((err e) (string-append \"refused: \" e))))\n",
    )
    .unwrap();
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!(
            "[filesystem]\nroot = {:?}\n[keys]\ndir = {:?}\n",
            root.join("fs").display().to_string(),
            root.join("keys").display().to_string()
        ),
    )
    .unwrap();
    let actor = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let package = std::fs::canonicalize(actor.join("actor.wasm")).unwrap();
    let stock = std::fs::read_to_string(actor.join("manifest.toml")).unwrap();
    // a manifest named `name`, its package line replaced by `package` ("" for none),
    // with a keys block granting `keys` (a TOML list), or none, in place of the
    // stock manifest's keys = ["*"]
    let manifest = |name: &str, package: &str, keys: Option<&str>| {
        assert!(stock.contains("[[handler]]\ntype = \"keys\"\nkeys = [\"*\"]\n"));
        let mut text = stock
            .replace("[[handler]]\ntype = \"keys\"\nkeys = [\"*\"]\n", "")
            .replace("package = \"./actor.wasm\"", package)
            .replace(
                "name = \"wisp-interpreter\"",
                &format!("name = \"{name}\"\ninitial_state = \"start probe.wisp\""),
            );
        if let Some(keys) = keys {
            text.push_str(&format!("\n[[handler]]\ntype = \"keys\"\nkeys = {keys}\n"));
        }
        let path = root.join(format!("{name}.toml"));
        std::fs::write(&path, text).unwrap();
        path
    };

    let daemon = Daemon::start_with(&root, &["--config", config.to_str().unwrap()]);
    daemon.ok(&["new", "host"]);
    daemon.ok(&["eval", "host", "(key-new \"k1\")"]);
    let spawn = |path: PathBuf| {
        daemon.run(&[
            "eval",
            "host",
            &format!("(spawn-actor \"{}\")", path.display()),
        ])
    };
    // the probe's answer in session `name`, once its start file has run
    let probe = |name: &str| {
        let deadline = Instant::now() + Duration::from_secs(20);
        loop {
            let out = daemon.cli(&["eval", name, "r"]);
            if out.status.success() {
                return text(&out.stdout);
            }
            assert!(Instant::now() < deadline, "{name}: {}", text(&out.stderr));
            std::thread::sleep(Duration::from_millis(200));
        }
    };

    let with_path = format!("package = \"{}\"", package.display());
    for (name, line) in [
        ("path", with_path.as_str()),
        ("builtin", "package = \"built-in\""),
    ] {
        let out = spawn(manifest(name, line, Some("[]")));
        assert!(!out.contains("error"), "{name}: {out}");
        let r = probe(name);
        assert!(
            r.starts_with("refused: "),
            "{name} signed with keys = []: {r}"
        );
    }
    // no package line: refused at spawn, so nothing runs to sign
    let out = spawn(manifest("nopackage", "", Some("[]")));
    assert!(out.contains("bad-manifest"), "{out}");
    let missing = daemon.cli(&["eval", "nopackage", "r"]);
    assert!(
        !missing.status.success(),
        "a child with no package line runs"
    );
    // no keys block: no keys, not the spawner's
    let out = spawn(manifest("noblock", &with_path, None));
    assert!(!out.contains("error"), "{out}");
    let r = probe("noblock");
    assert!(
        r.starts_with("refused: "),
        "a child with no keys block signed: {r}"
    );
    // the control: granted k1, it signs
    let out = spawn(manifest("granted", &with_path, Some("[\"k1\"]")));
    assert!(!out.contains("error"), "{out}");
    assert_eq!(probe("granted"), "signed");
    let _ = std::fs::remove_dir_all(&root);
}

/// 0289: out of file descriptors, the daemon's own port backs off and keeps
/// serving once descriptors free up. Before, an accept error returned from
/// `serve` and the daemon exited, ending every session. The test lowers the
/// running daemon's RLIMIT_NOFILE (prlimit) to what it already has open, so its
/// next accept fails, connects, waits, and then restores the limit.
#[test]
fn the_daemon_survives_running_out_of_descriptors() {
    let root = std::env::temp_dir().join(format!("wisp-fds-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    let mut daemon = Daemon::start(&root);
    daemon.ok(&["new", "a"]);
    let pid = daemon.child.id() as libc::pid_t;
    let open = std::fs::read_dir(format!("/proc/{pid}/fd"))
        .unwrap()
        .count() as u64;
    let mut saved = libc::rlimit {
        rlim_cur: 0,
        rlim_max: 0,
    };
    let lowered = libc::rlimit {
        rlim_cur: open,
        rlim_max: libc::RLIM_INFINITY,
    };
    // keep the hard limit as it is: lower only the soft one
    assert_eq!(
        unsafe { libc::prlimit(pid, libc::RLIMIT_NOFILE, std::ptr::null(), &mut saved) },
        0
    );
    let lowered = libc::rlimit {
        rlim_max: saved.rlim_max,
        ..lowered
    };
    assert_eq!(
        unsafe { libc::prlimit(pid, libc::RLIMIT_NOFILE, &lowered, std::ptr::null_mut()) },
        0
    );
    // a client the daemon can't accept yet: it waits in the backlog
    let waiting = std::net::TcpStream::connect(("127.0.0.1", daemon.port)).unwrap();
    std::thread::sleep(Duration::from_millis(1500));
    assert!(
        daemon.child.try_wait().unwrap().is_none(),
        "the daemon exited when it ran out of descriptors"
    );
    assert_eq!(
        unsafe { libc::prlimit(pid, libc::RLIMIT_NOFILE, &saved, std::ptr::null_mut()) },
        0
    );
    drop(waiting);
    // descriptors back: it serves again, and the session is still there
    let deadline = Instant::now() + Duration::from_secs(10);
    loop {
        let out = daemon.cli(&["eval", "a", "(+ 1 2)"]);
        if out.status.success() {
            assert_eq!(text(&out.stdout), "3");
            break;
        }
        assert!(Instant::now() < deadline, "{}", text(&out.stderr));
        std::thread::sleep(Duration::from_millis(100));
    }
    let _ = std::fs::remove_dir_all(&root);
}

/// `wait`'s waiting count on `cursor`, from `cursors` (its last column).
fn waiting(daemon: &Daemon, session: &str, cursor: &str) -> usize {
    daemon
        .ok(&["cursors", session])
        .lines()
        .find(|line| line.split_whitespace().next() == Some(cursor))
        .and_then(|line| line.split_whitespace().last())
        .and_then(|n| n.parse().ok())
        .unwrap_or(0)
}

/// 0323: a parked `wait` ends when its client goes away. A Monitor kills its
/// wait client every 30 minutes, and the daemon used to keep each one parked
/// until the session next recorded a firing: hundreds per session.
#[test]
fn a_killed_wait_client_leaves_no_parked_wait() {
    let work = std::env::temp_dir().join(format!("wisp-wait-killed-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&work);
    std::fs::create_dir_all(&work).unwrap();
    let daemon = Daemon::start(&work);
    daemon.ok(&["new", "a"]);
    let mut client = Command::new(BIN)
        .args(["-p", &daemon.port.to_string(), "wait", "a"])
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .spawn()
        .unwrap();
    let parked = Instant::now() + Duration::from_secs(10);
    while waiting(&daemon, "a", "wait") != 1 {
        assert!(Instant::now() < parked, "the wait never parked");
        std::thread::sleep(Duration::from_millis(50));
    }
    client.kill().unwrap();
    client.wait().unwrap();
    let gone = Instant::now() + Duration::from_secs(1);
    while waiting(&daemon, "a", "wait") != 0 {
        assert!(
            Instant::now() < gone,
            "the killed client's wait is still parked"
        );
        std::thread::sleep(Duration::from_millis(50));
    }
    // and a new wait still gets the next firing
    let mut again = Command::new(BIN)
        .args(["-p", &daemon.port.to_string(), "wait", "a"])
        .stdout(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    while waiting(&daemon, "a", "wait") != 1 {
        std::thread::sleep(Duration::from_millis(50));
    }
    daemon.ok(&["eval", "a", "(define on-tick (lambda (name) 7))"]);
    daemon.ok(&["eval", "a", "(set-interval \"beat\" 50)"]);
    let done = Instant::now() + Duration::from_secs(10);
    while again.try_wait().unwrap().is_none() {
        assert!(Instant::now() < done, "the new wait never woke");
        std::thread::sleep(Duration::from_millis(50));
    }
    let _ = std::fs::remove_dir_all(&work);
}

/// Ticket t-175359: an app of two actors, one calling the other, in a session. SESSION spawns
/// `store` and `front` (interpreters, with a bare rpc block, so the session's own rule), then
/// has `front` call `store`. What `front`'s call gave, as the session prints it.
fn sibling_call(daemon: &Daemon, session: &str) -> String {
    let spawn = |name: &str| {
        daemon.ok(&[
            "eval",
            session,
            &format!(
                "(define {name} (match (spawn-actor \"inline:\nname = \\\"{name}\\\"\n\
                 version = \\\"0.1.0\\\"\npackage = \\\"built-in\\\"\n\
                 [[handler]]\ntype = \\\"runtime\\\"\n[[handler]]\ntype = \\\"rpc\\\"\n\") \
                 ((ok id) id) ((err e) (error e))))"
            ),
        ])
    };
    spawn("store");
    spawn("front");
    // the session may always call what it spawned
    daemon.ok(&[
        "eval",
        session,
        "(call store \"theater:simple/wisp.evaluate\" \"(define kept 42)\")",
    ]);
    daemon.ok(&[
        "eval",
        session,
        "(call front \"theater:simple/wisp.evaluate\" (string-append \"(call \\\"\" store \
         \"\\\" \\\"theater:simple/wisp.evaluate\\\" \\\"kept\\\")\"))",
    ])
}

/// A directory of its own for a test, and in it a config.toml: `fs` under it as the sessions'
/// filesystem root, then `more`.
fn configured(test: &str, more: &str) -> (PathBuf, String) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/daemon-test")
        .join(format!("{}-{test}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(root.join("fs")).unwrap();
    let config = root.join("config.toml");
    std::fs::write(
        &config,
        format!(
            "[filesystem]\nroot = {:?}\n{more}",
            root.join("fs").display().to_string()
        ),
    )
    .unwrap();
    let config = config.display().to_string();
    (root, config)
}

#[test]
fn actors_a_plain_session_spawns_can_call_each_other() {
    let (root, config) = configured("siblings", "");
    let daemon = Daemon::start_with(&root, &["--config", &config]);
    daemon.ok(&["new", "app"]);
    let got = sibling_call(&daemon, "app");
    assert!(got.contains("42") && !got.contains("refused"), "{got}");
    let _ = std::fs::remove_dir_all(&root);
}

/// `[rpc] callers` narrows every session, and what they spawn, at once. One session can still
/// have a rule of its own, from its manifest; with `package = "built-in"` that session is the
/// daemon's interpreter, so it requires files from disk as a plain one does.
#[test]
fn rpc_callers_narrows_sessions_and_a_manifest_sets_its_own() {
    let (root, config) = configured("callers", "[rpc]\ncallers = []\n");
    std::fs::write(
        root.join("fs/lib.wisp"),
        "(module lib (provide hello) (define hello (lambda () \"from disk\")))\n",
    )
    .unwrap();
    let stock =
        std::fs::read_to_string(Path::new(env!("CARGO_MANIFEST_DIR")).join("../manifest.toml"))
            .unwrap();
    let open = root.join("open.toml");
    std::fs::write(
        &open,
        stock
            .replace("package = \"./actor.wasm\"", "package = \"built-in\"")
            .replace("type = \"rpc\"", "type = \"rpc\"\ncallers = [\"any\"]"),
    )
    .unwrap();

    let daemon = Daemon::start_with(&root, &["--config", &config]);
    daemon.ok(&["new", "closed"]);
    let got = sibling_call(&daemon, "closed");
    assert!(got.contains("no actor (only the host)"), "{got}");
    for actor in ["store", "front"] {
        daemon.ok(&["stop", actor]);
    }

    daemon.ok(&["new", "open", "--manifest", open.to_str().unwrap()]);
    let got = sibling_call(&daemon, "open");
    assert!(got.contains("42") && !got.contains("refused"), "{got}");
    assert_eq!(
        daemon.ok(&["eval", "open", "(require lib \"lib.wisp\") (hello)"]),
        "from disk"
    );
    let _ = std::fs::remove_dir_all(&root);
}

/// A name that is no caller stops `serve`, rather than quietly letting nobody in.
#[test]
fn a_misspelled_rpc_caller_is_a_config_error() {
    let (root, config) = configured("bad-callers", "[rpc]\ncallers = [\"anyone\"]\n");
    let out = Command::new(BIN)
        .args(["-p", "0", "--config", &config, "serve"])
        .env("HOME", &root)
        .output()
        .unwrap();
    assert!(!out.status.success());
    let error = text(&out.stderr);
    assert!(error.contains("[rpc] callers: \"anyone\""), "{error}");
    let _ = std::fs::remove_dir_all(&root);
}
