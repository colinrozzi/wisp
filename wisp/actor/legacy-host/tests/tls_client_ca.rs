//! `[tcp.client_tls] ca_cert`: a daemon that trusts only its own CA (field 0268, for the
//! field's gate test). A test CA signs a certificate for "localhost"; one daemon serves TLS
//! with it, and a session on a daemon whose config names the CA upgrades to it, while a
//! daemon without that line (the web roots) refuses the same server.

use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output};
use std::time::{Duration, Instant};

const BIN: &str = env!("CARGO_BIN_EXE_theater-repl");

/// A daemon on a free port with `--config config`, killed when dropped.
struct Daemon {
    child: Child,
    port: u16,
}

impl Daemon {
    fn start(work: &Path, config: &Path) -> Self {
        let port = free_port();
        let child = Command::new(BIN)
            .args(["-p", &port.to_string(), "--config"])
            .arg(config)
            .arg("serve")
            .current_dir(work)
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
        Command::new(BIN)
            .args(["-p", &self.port.to_string()])
            .args(args)
            .output()
            .unwrap()
    }

    /// Evaluate `form` in session `id`: what it printed, an error included.
    fn eval(&self, id: &str, form: &str) -> String {
        let out = self.cli(&["eval", id, form]);
        format!("{}{}", text(&out.stdout), text(&out.stderr))
    }

    fn new_session(&self, name: &str) -> String {
        let out = self.cli(&["new", name]);
        assert!(out.status.success(), "new {name}: {}", text(&out.stderr));
        text(&out.stdout)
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

fn free_port() -> u16 {
    std::net::TcpListener::bind("127.0.0.1:0")
        .unwrap()
        .local_addr()
        .unwrap()
        .port()
}

fn dir(name: &str) -> PathBuf {
    let d = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/tls-client-ca-test")
        .join(format!("{}-{name}", std::process::id()));
    let _ = std::fs::remove_dir_all(&d);
    std::fs::create_dir_all(&d).unwrap();
    d
}

/// A session that listens on `port` and upgrades each connection to TLS as the field's gate
/// does: "active-tls" queues the upgrade before the read loop's first read, so a client's
/// ClientHello is never read (and echoed) as plain bytes, a race "active" then tcp-tls-server
/// lost on a second connection. It echoes what it reads.
const SERVE: &str = r#"
(event-buffer 64)
(define on-connection (lambda (cid)
  (begin (tcp-activate cid)
    (match (tcp-set-active cid "active-tls") ((ok x) "upgrading") ((err e) e)))))
(define on-data (lambda (e) (tcp-send (car e) (car (cdr e)))))
"#;

/// connect to `port` and upgrade to TLS checking the certificate against "localhost"
fn upgrade(port: u16) -> String {
    format!(
        r#"(match (tcp-connect "127.0.0.1:{port}")
             ((ok c) (match (tcp-tls-client c "localhost") ((ok x) "tls ok") ((err e) (string-append "tls failed: " e))))
             ((err e) (string-append "no connect: " e)))"#
    )
}

#[test]
fn a_daemon_trusts_only_the_ca_its_config_names() {
    use rcgen::{BasicConstraints, CertificateParams, DnType, IsCa, KeyPair};
    let ca_key = KeyPair::generate().unwrap();
    let mut ca_params = CertificateParams::new(Vec::<String>::new()).unwrap();
    ca_params.is_ca = IsCa::Ca(BasicConstraints::Unconstrained);
    ca_params
        .distinguished_name
        .push(DnType::CommonName, "field test CA");
    let ca = ca_params.self_signed(&ca_key).unwrap();
    let server_key = KeyPair::generate().unwrap();
    let server = CertificateParams::new(vec!["localhost".to_string()])
        .unwrap()
        .signed_by(&server_key, &ca, &ca_key)
        .unwrap();

    let trusting = dir("trusting");
    std::fs::write(trusting.join("ca.pem"), ca.pem()).unwrap();
    std::fs::write(trusting.join("cert.pem"), server.pem()).unwrap();
    std::fs::write(trusting.join("key.pem"), server_key.serialize_pem()).unwrap();
    let config = trusting.join("config.toml");
    std::fs::write(
        &config,
        format!(
            "[tcp.server_tls]\ncert = \"{}\"\nkey = \"{}\"\n[tcp.client_tls]\nca_cert = \"{}\"\n",
            trusting.join("cert.pem").display(),
            trusting.join("key.pem").display(),
            trusting.join("ca.pem").display()
        ),
    )
    .unwrap();
    let a = Daemon::start(&trusting, &config);
    let port = free_port();
    let server_session = a.new_session("server");
    assert!(!a.eval(&server_session, SERVE).contains("error"));
    let listening = a.eval(
        &server_session,
        &format!(r#"(tcp-listen "127.0.0.1:{port}")"#),
    );
    assert!(listening.starts_with("(ok"), "listen: {listening}");

    // the daemon that names the CA upgrades to a server whose certificate it signed
    let client = a.new_session("client");
    assert_eq!(a.eval(&client, &upgrade(port)), "tls ok");

    // after the handshake, the certificate the server presented: its DER's sha256 (theater #286),
    // what a client verifying by CA signs over; a plain connection has none
    use sha2::{Digest, Sha256};
    let want: String = Sha256::digest(server.der())
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect();
    let got = a.eval(
        &client,
        &format!(
            r#"(match (tcp-connect "127.0.0.1:{port}")
                 ((ok c) (match (tcp-tls-client c "localhost")
                           ((ok x) (match (tcp-peer-cert-sha256 c) ((ok h) h) ((err e) (string-append "no hash: " e))))
                           ((err e) (string-append "tls failed: " e))))
                 ((err e) (string-append "no connect: " e)))"#
        ),
    );
    assert_eq!(
        got.trim_matches('"'),
        want,
        "the presented certificate's sha256"
    );
    let plain = a.eval(
        &client,
        &format!(
            r#"(match (tcp-connect "127.0.0.1:{port}")
                 ((ok c) (match (tcp-peer-cert-sha256 c) ((ok h) (string-append "hash " h)) ((err e) "no hash")))
                 ((err e) "no connect"))"#
        ),
    );
    assert_eq!(
        plain.trim_matches('"'),
        "no hash",
        "a plain connection has no peer certificate"
    );

    // a daemon without the line uses the web roots, which don't know the test CA
    let plain = dir("plain");
    let plain_config = plain.join("config.toml");
    std::fs::write(&plain_config, "").unwrap();
    let b = Daemon::start(&plain, &plain_config);
    let other = b.new_session("client");
    let refused = b.eval(&other, &upgrade(port));
    assert!(refused.starts_with("tls failed"), "{refused}");
}
