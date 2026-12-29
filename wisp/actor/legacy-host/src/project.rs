//! The project a command runs in: the nearest folder, walking up from the current
//! one, that has a [`FILE`]. The folder carries what a shell would otherwise have to
//! remember between commands: which daemon (its port), what that daemon's sessions
//! may read and write (the folder, by default), and which session a command means
//! when it names none.
//!
//! The daemon starts itself: [`Project::ready`] runs before every client command,
//! and starts `serve` in the project folder when nothing listens on the port. A
//! daemon knows its project's folder and is asked for it first, so a command never
//! reaches a daemon that happens to have the same port. It stops itself when the
//! project is [`gone`]: nobody can run `down` in a deleted folder.
//!
//! `-p` or `$THEATER_REPL_PORT` names a daemon outright, and then no project file is
//! used, as `GIT_DIR` does for git.
use crate::{ReplConfig, parse_config};
use anyhow::{Context, Result};
use serde_json::json;
use sha2::{Digest, Sha256};
use std::io::{ErrorKind, Read, Seek, SeekFrom};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};
use wisp_interpreter_actor::transport;

pub const FILE: &str = ".theater-repl.toml";

/// How long a daemon may take to start, and to say which project it is.
const START_LIMIT: Duration = Duration::from_secs(60);

/// How often a daemon looks whether its project is still there.
const CHECK: Duration = Duration::from_secs(5);

pub struct Project {
    pub dir: PathBuf,
    pub port: u16,
    /// The session a command uses when it names none; made when it's missing.
    pub session: String,
    /// The file, as the config of the project's daemon.
    pub config: ReplConfig,
}

/// The nearest project file at or above `start`.
pub fn find(start: &Path) -> Option<PathBuf> {
    start
        .ancestors()
        .map(|dir| dir.join(FILE))
        .find(|file| file.is_file())
}

/// Return once the project in `dir` is gone: its [`FILE`] was missing twice in a row,
/// `every` apart. Once isn't enough, as an editor or git may replace the file by
/// removing it first. Not being able to look (no permission, an I/O error) isn't
/// gone either.
async fn gone_checking(dir: &Path, every: Duration) {
    let file = dir.join(FILE);
    let mut missing = false;
    loop {
        tokio::time::sleep(every).await;
        let now = match tokio::fs::metadata(&file).await {
            Ok(found) => !found.is_file(),
            Err(error) => matches!(error.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory),
        };
        if missing && now {
            return;
        }
        missing = now;
    }
}

/// For a daemon: return once its project is gone. Never, for a daemon that is no
/// project's.
pub async fn gone(dir: Option<&str>) {
    match dir {
        Some(dir) => gone_checking(Path::new(dir), CHECK).await,
        None => std::future::pending().await,
    }
}

impl Project {
    /// The project the current folder is in, if any.
    pub fn here() -> Result<Option<Self>> {
        // A folder that has been deleted is in no project.
        let Ok(cwd) = std::env::current_dir() else {
            return Ok(None);
        };
        find(&cwd).map(|file| Self::read(&file)).transpose()
    }

    fn read(file: &Path) -> Result<Self> {
        let mut config = parse_config(file)?;
        let dir = file.parent().unwrap_or(Path::new("/")).to_path_buf();
        config.paths_from(&dir);
        config.filesystem.root.get_or_insert_with(|| dir.clone());
        let port = config.port.unwrap_or_else(|| derived_port(&dir));
        anyhow::ensure!(port != 0, "{}: port 0 is no port", file.display());
        let session = config.session.clone().unwrap_or_else(|| "main".into());
        anyhow::ensure!(
            !session.is_empty() && !is_form(&session),
            "{}: session {session:?} must be one word",
            file.display()
        );
        Ok(Self {
            dir,
            port,
            session,
            config,
        })
    }

    /// What this project's daemon answers to the `project` op.
    pub fn name(&self) -> String {
        self.dir.display().to_string()
    }

    /// Make sure this project's own daemon is on its port. Without `start`, it is
    /// an error if it isn't running.
    pub async fn ready(&self, start: Option<&[String]>) -> Result<()> {
        let deadline = Instant::now() + START_LIMIT;
        let mut started: Option<Started> = None;
        loop {
            match self.ask().await? {
                Answer::Ours => {
                    if let Some(started) = started {
                        eprintln!(
                            "theater-repl: started this project's daemon on 127.0.0.1:{} (log: {})",
                            self.port,
                            started.log.display()
                        );
                    }
                    return Ok(());
                }
                Answer::NotRunning => match (&mut started, start) {
                    (_, None) => anyhow::bail!(
                        "no theater-repl daemon is running for this project ({}, port {})",
                        self.name(),
                        self.port
                    ),
                    (None, Some(args)) => started = Some(self.start(args)?),
                    // Two first commands at once start two daemons, and the one that
                    // finds the port taken exits. So an exit is a failure only while
                    // nothing listens, which was just seen; ask once more, in case the
                    // other bound the port in between.
                    (Some(started), _) => {
                        if let Some(status) = started.child.try_wait()?
                            && matches!(self.ask().await?, Answer::NotRunning)
                        {
                            anyhow::bail!(
                                "this project's daemon did not start ({status}):\n{}",
                                started.said()
                            );
                        }
                    }
                },
                // A daemon going down: wait until its port is free.
                Answer::Closed => {}
            }
            anyhow::ensure!(
                Instant::now() < deadline,
                "this project's daemon did not answer on 127.0.0.1:{} in {}s{}",
                self.port,
                START_LIMIT.as_secs(),
                started
                    .map(|s| format!(" (log: {})", s.log.display()))
                    .unwrap_or_default()
            );
            tokio::time::sleep(Duration::from_millis(50)).await;
        }
    }

    async fn ask(&self) -> Result<Answer> {
        let stream = match tokio::net::TcpStream::connect(("127.0.0.1", self.port)).await {
            Ok(stream) => stream,
            Err(error) if error.kind() == ErrorKind::ConnectionRefused => {
                return Ok(Answer::NotRunning);
            }
            Err(error) => {
                return Err(error).with_context(|| format!("connecting to port {}", self.port));
            }
        };
        let answer = tokio::time::timeout(
            START_LIMIT,
            transport::exchange(stream, json!({ "op": "project" })),
        )
        .await
        .with_context(|| format!("nothing answered on port {}", self.port))?;
        let whose = match answer {
            Ok((true, dir)) if dir == self.name() => return Ok(Answer::Ours),
            Ok((true, dir)) if !dir.is_empty() => format!("the daemon of {dir}"),
            Ok(_) => "a daemon that isn't a project's".to_string(),
            Err(error) if error.is::<serde_json::Error>() => {
                "a program that isn't theater-repl".to_string()
            }
            Err(_) => return Ok(Answer::Closed),
        };
        anyhow::bail!(
            "port {port} is this project's ({file}), but {whose} is on it\n\
             give this project another port there (port = N), or stop that daemon: \
             theater-repl -p {port} down",
            port = self.port,
            file = self.dir.join(FILE).display(),
        )
    }

    /// Start `serve` in the project folder, in a session of its own so that it
    /// outlives this command, its shell and its terminal, logging to a file.
    fn start(&self, args: &[String]) -> Result<Started> {
        use std::os::unix::process::CommandExt;
        let log = log_path(self.port)?;
        if let Some(dir) = log.parent() {
            std::fs::create_dir_all(dir).with_context(|| format!("creating {}", dir.display()))?;
        }
        let file = std::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(&log)
            .with_context(|| format!("opening the daemon's log {}", log.display()))?;
        let before = file.metadata()?.len();
        let mut command = Command::new(std::env::current_exe()?);
        command
            .args(args)
            .arg("serve")
            .current_dir(&self.dir)
            .stdin(Stdio::null())
            .stdout(file.try_clone()?)
            .stderr(file);
        // SAFETY: setsid is async-signal-safe, and touches nothing of the parent's.
        unsafe {
            command.pre_exec(|| match libc::setsid() {
                -1 => Err(std::io::Error::last_os_error()),
                _ => Ok(()),
            });
        }
        let child = command.spawn().context("starting this project's daemon")?;
        Ok(Started { child, log, before })
    }
}

enum Answer {
    Ours,
    NotRunning,
    /// Accepted, then closed without an answer.
    Closed,
}

struct Started {
    child: Child,
    log: PathBuf,
    /// The log's length before this start.
    before: u64,
}

impl Started {
    /// What the daemon has logged since it was started.
    fn said(&self) -> String {
        let read = || {
            let mut file = std::fs::File::open(&self.log)?;
            file.seek(SeekFrom::Start(self.before))?;
            let mut bytes = Vec::new();
            file.read_to_end(&mut bytes)?;
            Ok::<_, std::io::Error>(String::from_utf8_lossy(&bytes).trim().to_string())
        };
        read().unwrap_or_else(|error| format!("(can't read {}: {error})", self.log.display()))
    }
}

/// `$XDG_STATE_HOME/theater-repl/PORT.log`, by default under ~/.local/state.
fn log_path(port: u16) -> Result<PathBuf> {
    let state = match std::env::var_os("XDG_STATE_HOME").filter(|dir| !dir.is_empty()) {
        Some(dir) => PathBuf::from(dir),
        None => PathBuf::from(std::env::var_os("HOME").context("no $HOME for the daemon's log")?)
            .join(".local/state"),
    };
    Ok(state.join(format!("theater-repl/{port}.log")))
}

/// The port of a project whose file names none: 20000 to 31999, from its folder's
/// path, so it is the same every time and two checkouts of one repo differ. (Below
/// the ports Linux and macOS hand out to outgoing connections.)
fn derived_port(dir: &Path) -> u16 {
    use std::os::unix::ffi::OsStrExt;
    let hash = Sha256::digest(dir.as_os_str().as_bytes());
    20000 + (u32::from_be_bytes([hash[0], hash[1], hash[2], hash[3]]) % 12000) as u16
}

/// Whether `eval`'s only argument is a form for the project's session, not the name
/// of a session: "-" (stdin), or text no session name looks like.
pub fn is_form(argument: &str) -> bool {
    argument == "-"
        || argument.contains(char::is_whitespace)
        || argument.starts_with(['(', '\'', '`', ',', '"', '#'])
}

#[cfg(test)]
mod tests {
    use super::*;

    fn scratch(name: &str) -> PathBuf {
        let dir = std::env::temp_dir().join(format!("repl-project-{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(dir.join("a/b")).unwrap();
        dir
    }

    #[test]
    fn the_nearest_file_going_up_is_the_project() {
        let dir = scratch("find");
        std::fs::write(dir.join(FILE), "").unwrap();
        assert_eq!(find(&dir.join("a/b")), Some(dir.join(FILE)));
        std::fs::write(dir.join("a").join(FILE), "").unwrap();
        assert_eq!(find(&dir.join("a/b")), Some(dir.join("a").join(FILE)));
        assert_eq!(find(&dir), Some(dir.join(FILE)));
        std::fs::remove_dir_all(dir).unwrap();
    }

    #[tokio::test]
    async fn a_project_is_gone_when_its_file_stays_missing() {
        let dir = scratch("gone");
        let file = dir.join(FILE);
        std::fs::write(&file, "").unwrap();
        let every = Duration::from_secs(2);
        let gone = gone_checking(&dir, every);
        tokio::pin!(gone);
        // there; then missing at one check only (at 4 s); then there again
        let there = tokio::time::timeout(Duration::from_secs(3), &mut gone).await;
        assert!(there.is_err());
        std::fs::remove_file(&file).unwrap();
        let once = tokio::time::timeout(Duration::from_secs(2), &mut gone).await;
        assert!(once.is_err());
        std::fs::write(&file, "").unwrap();
        let back = tokio::time::timeout(every * 3, &mut gone).await;
        assert!(back.is_err());
        std::fs::remove_dir_all(&dir).unwrap();
        tokio::time::timeout(Duration::from_secs(30), &mut gone)
            .await
            .expect("the folder was deleted");
    }

    #[test]
    fn an_empty_file_is_enough() {
        let dir = scratch("empty");
        let file = dir.join(FILE);
        std::fs::write(&file, "").unwrap();
        let project = Project::read(&file).unwrap();
        assert_eq!(project.config.filesystem.root.as_ref(), Some(&dir));
        assert_eq!(project.session, "main");
        assert!((20000..32000).contains(&project.port));
        assert_eq!(project.port, Project::read(&file).unwrap().port);
        assert_ne!(derived_port(&dir), derived_port(&dir.join("a")));
        std::fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn paths_in_the_file_are_relative_to_its_folder() {
        let dir = scratch("paths");
        let file = dir.join(FILE);
        std::fs::write(
            &file,
            "port = 7801\nsession = \"dev\"\n[filesystem]\nroot = \"a\"\n[keys]\ndir = \"/k\"\n\
             [tcp.client_tls]\nca_cert = \"ca.pem\"\n\
             [[service]]\nname = \"web\"\nstart = \"web.wisp\"\nmanifest = \"web.toml\"\n",
        )
        .unwrap();
        let project = Project::read(&file).unwrap();
        assert_eq!((project.port, project.session.as_str()), (7801, "dev"));
        let config = project.config;
        assert_eq!(config.filesystem.root, Some(dir.join("a")));
        assert_eq!(config.keys.unwrap().dir, PathBuf::from("/k"));
        assert_eq!(
            config.tcp.unwrap().client_tls.unwrap().ca_cert,
            dir.join("ca.pem")
        );
        assert_eq!(config.services[0].manifest, Some(dir.join("web.toml")));
        // relative to the filesystem root, as in any config
        assert_eq!(config.services[0].start, Some(PathBuf::from("web.wisp")));
        for bad in [
            "port = 0",
            "session = \"\"",
            "session = \"a b\"",
            "prot = 1",
        ] {
            std::fs::write(&file, bad).unwrap();
            assert!(Project::read(&file).is_err(), "{bad}");
        }
        std::fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn a_lone_eval_argument_is_a_form_or_a_name() {
        for form in ["-", "(+ 1 2)", "'x", "\"hi\"", "#t", "`(a)", "\n(f)"] {
            assert!(is_form(form), "{form}");
        }
        for name in ["main", "a1b2c3d4", "ticket-viewer", "42"] {
            assert!(!is_form(name), "{name}");
        }
    }
}
