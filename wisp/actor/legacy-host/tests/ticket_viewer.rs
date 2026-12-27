//! The ticket viewer (`wisp/examples/tickets`) as it ships: bundled for its own manifest and
//! run as a service through the real `theater-repl` binary, over stand-ins for ntwk's node
//! and ntwk-tickets' core (`fixtures/tickets-core.wisp`), so it needs neither repo.

use std::io::{Read, Write};
use std::net::{TcpListener, TcpStream};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

use wisp_interpreter_actor::bundle;

const BIN: &str = env!("CARGO_BIN_EXE_theater-repl");
const FILES: [&str; 4] = ["start.wisp", "viewer.wisp", "core.wisp", "pages.wisp"];

/// A daemon whose one service is the viewer, brought down when dropped.
struct Viewer {
    daemon: Child,
    port: u16,
    pages: u16,
    home: PathBuf,
}

fn free_ports() -> (u16, u16) {
    let a = TcpListener::bind("127.0.0.1:0").unwrap();
    let b = TcpListener::bind("127.0.0.1:0").unwrap();
    let port = |l: &TcpListener| l.local_addr().unwrap().port();
    (port(&a), port(&b))
}

impl Viewer {
    fn start(compiled: bool) -> Self {
        let here = Path::new(env!("CARGO_MANIFEST_DIR"));
        let app = here.join("../../examples/tickets");
        let root = here
            .join("target/ticket-viewer-test")
            .join(format!("{}-{compiled}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        let home = root.join("fs/home");
        let packages = root.join("packages");
        std::fs::create_dir_all(&home).unwrap();
        std::fs::create_dir_all(&packages).unwrap();

        granite::compiler::compile(
            &here.join("tests/fixtures/tickets-core.wisp"),
            &packages.join("tickets-core"),
            Default::default(),
        )
        .unwrap();
        // the viewer only spawns the node and hands its id to the core
        std::fs::copy(
            here.join("tests/fixtures/not-wisp.wasm"),
            packages.join("ntwk-node.wasm"),
        )
        .unwrap();

        let (port, pages) = free_ports();
        let manifest = std::fs::read_to_string(app.join("manifest.toml"))
            .unwrap()
            .replace("HOME", &home.display().to_string())
            .replace("PACKAGES", &packages.display().to_string())
            .replace("127.0.0.1:7810", &format!("127.0.0.1:{pages}"));
        std::fs::write(root.join("manifest.toml"), &manifest).unwrap();
        let types: Vec<String> = manifest
            .lines()
            .collect::<Vec<_>>()
            .windows(2)
            .filter(|two| two[0] == "[[handler]]")
            .map(|two| two[1].split('"').nth(1).unwrap().to_string())
            .collect();
        let mut sources = bundle::std_built_in();
        for name in FILES {
            let text = std::fs::read_to_string(app.join(name)).unwrap();
            sources.insert(format!("tickets/{name}"), text);
        }
        let mut shape = bundle::Shape::for_handlers(&types, false).unwrap();
        if compiled {
            shape.compile = vec![bundle::CompiledModule::parse("tickets/pages.wisp")];
        }
        bundle::build_built_in(&sources, &root.join("tickets-viewer"), &shape).unwrap();

        std::fs::write(
            root.join("config.toml"),
            format!(
                "[filesystem]\nroot = {:?}\n\n[[service]]\nname = \"tickets\"\nmanifest = {:?}\n",
                root.join("fs"),
                root.join("manifest.toml")
            ),
        )
        .unwrap();
        let daemon = Command::new(BIN)
            .args(["-p", &port.to_string(), "--config"])
            .arg(root.join("config.toml"))
            .arg("serve")
            .current_dir(&root)
            .stdout(Stdio::null())
            .stderr(std::fs::File::create(root.join("daemon.log")).unwrap())
            .spawn()
            .unwrap();
        let viewer = Self {
            daemon,
            port,
            pages,
            home,
        };
        viewer.until_up();
        viewer
    }

    fn cli(&self, args: &[&str]) -> String {
        let out = Command::new(BIN)
            .args(["-p", &self.port.to_string()])
            .args(args)
            .output()
            .unwrap();
        String::from_utf8_lossy(&out.stdout).into_owned()
    }

    fn until_up(&self) {
        let deadline = Instant::now() + Duration::from_secs(180);
        while TcpStream::connect(("127.0.0.1", self.pages)).is_err() {
            assert!(
                Instant::now() < deadline,
                "the viewer did not come up: {}",
                self.cli(&["services"])
            );
            std::thread::sleep(Duration::from_millis(100));
        }
    }

    /// (status, everything after the head)
    fn ask(&self, method: &str, target: &str) -> (u16, String) {
        let mut stream = TcpStream::connect(("127.0.0.1", self.pages)).unwrap();
        stream
            .set_read_timeout(Some(Duration::from_secs(20)))
            .unwrap();
        write!(stream, "{method} {target} HTTP/1.1\r\nHost: x\r\n\r\n").unwrap();
        let mut text = String::new();
        stream.read_to_string(&mut text).unwrap();
        let (head, body) = text.split_once("\r\n\r\n").unwrap();
        let status = head.split(' ').nth(1).unwrap().parse().unwrap();
        (status, body.to_string())
    }

    /// The page at `target`, which has to be there and hold each of `parts`
    fn shows(&self, target: &str, parts: &[&str]) -> String {
        let (status, page) = self.ask("GET", target);
        assert_eq!(status, 200, "{target}: {page}");
        for part in parts {
            assert!(page.contains(part), "{target} lacks {part}:\n{page}");
        }
        page
    }

    /// The core and node it says it started
    fn children(&self) -> Vec<String> {
        let ids = std::fs::read_to_string(self.home.join("children")).unwrap();
        ids.lines().map(String::from).collect()
    }
}

impl Drop for Viewer {
    fn drop(&mut self) {
        let _ = self.cli(&["down"]);
        let _ = self.daemon.kill();
        let _ = self.daemon.wait();
    }
}

#[test]
fn it_shows_the_tickets() {
    shows_projects_tickets_and_what_happened_to_one(Viewer::start(false));
}

/// As its README builds it, with the pages compiled. Not the same thing to test: a compiled
/// module's provides aren't bound quite as an interpreted one's are.
#[test]
fn it_shows_the_tickets_with_its_pages_compiled() {
    shows_projects_tickets_and_what_happened_to_one(Viewer::start(true));
}

fn shows_projects_tickets_and_what_happened_to_one(viewer: Viewer) {
    let projects = viewer.shows(
        "/",
        &[
            "<a href=\"/p/aa11aa11\">de&lt;mo&gt;</a>",
            "1 in-progress, 1 open, 1 closed",
            "3 members",
        ],
    );
    assert!(!projects.contains("bb22bb22"), "one still being joined");

    let all = viewer.shows(
        "/p/aa11aa11",
        &[
            "Close &lt;idle&gt; &amp; &quot;old&quot;",
            "t-c0ffee",
            "1 comment · 2 links",
            "all 3",
        ],
    );
    // its members, and what they are in it
    let member = |key: &str, what: &str| {
        format!("<li><span class=\"key\" title=\"{key}\">{key}</span>{what}</li>")
    };
    for (key, what) in [
        ("aaaa1111", ", its creator"),
        ("cccc3333", ", a manager"),
        ("dddd4444", ""),
    ] {
        let item = member(key, what);
        assert!(all.contains(&item), "{item}:\n{all}");
    }
    assert!(
        all.find("A part") < all.find("Close &lt;idle"),
        "in-progress first"
    );
    let open = viewer.shows("/p/aa11aa11?status=open", &["Close &lt;idle"]);
    assert!(
        !open.contains("A part") && !open.contains("Unreadable"),
        "{open}"
    );

    let ticket = viewer.shows(
        "/t/c0ffee01",
        &[
            "&lt;script&gt;alert(1)&lt;/script&gt;",
            "<a href=\"/t/c0ffee02\">A part</a>",
            "It was the &lt;b&gt;timer&lt;/b&gt;",
            "href=\"https://example.com/pull/12\"",
            "javascript:alert(1)",
        ],
    );
    assert!(
        !ticket.contains("<script") && !ticket.contains("href=\"javascript:"),
        "{ticket}"
    );
    viewer.shows(
        "/t/t-c0ffee02",
        &[
            "Part of <a href=\"/t/c0ffee01\">",
            // a runner opened it: whose it is
            "title=\"dddd4444\">dddd4444</span>, a runner of <span class=\"key\" title=\"aaaa1111\">",
        ],
    );
    // moved from the old format, it still goes by the id it had, which PRs and branches name
    for old in ["/t/t-01dbee", "/t/01dbeef1"] {
        viewer.shows(
            old,
            &["Close &lt;idle", "t-01dbee</span> before it was moved"],
        );
    }

    // the start of an id does, if it is one ticket's
    let (status, page) = viewer.ask("GET", "/t/c0ffee");
    assert!(status == 404 && page.contains("More than one"), "{page}");
    for missing in ["/t/", "/t/000000", "/p/zzzzzz", "/nowhere"] {
        assert_eq!(viewer.ask("GET", missing).0, 404, "{missing}");
    }
    assert_eq!(viewer.ask("POST", "/").0, 405);
    // the core's error is the page's
    let (status, page) = viewer.ask("GET", "/t/dead0003");
    assert!(
        status == 502 && page.contains("no &lt;such&gt; ticket"),
        "{page}"
    );

    // Its core ends, so it does; the daemon starts it again, and it stops the node the first
    // one left, rather than have two write to one store.
    let before = viewer.children();
    assert_eq!(before.len(), 2);
    viewer.cli(&["new", "killer"]);
    // The core signs with the user's key: only the viewer may call it, and only it the node
    for id in &before {
        let call = format!("(call \"{id}\" \"ntwk:tickets/core.projects\")");
        let said = viewer.cli(&["eval", "killer", &call]);
        assert!(said.contains("rpc refused"), "{said}");
    }
    viewer.cli(&["eval", "killer", &format!("(stop-actor \"{}\")", before[0])]);
    let deadline = Instant::now() + Duration::from_secs(180);
    while viewer.children().len() != 2 || viewer.children() == before {
        assert!(Instant::now() < deadline, "{}", viewer.cli(&["services"]));
        std::thread::sleep(Duration::from_millis(100));
    }
    viewer.until_up();
    viewer.shows("/", &["de&lt;mo&gt;"]);
    let running = viewer.cli(&["eval", "killer", "(list-actors)"]);
    for id in &before {
        assert!(!running.contains(id), "{id} is still running: {running}");
    }
    for id in &viewer.children() {
        assert!(running.contains(id), "{id} isn't running: {running}");
    }
}
