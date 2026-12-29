//! A daemon that another program started and owns: `serve --owned`, as `theater-repl-mcp`
//! runs it. The owner holds the other end of the daemon's stdin and writes nothing to it.
//! However the owner ends (it returns, is killed, crashes), the system closes that end, the
//! daemon reads the end of its input, and goes down. That is how a pipe works everywhere,
//! so it needs neither a signal the owner might not live to send nor Linux's prctl.
//!
//! On stdout the owner gets one line: `{"port":N,"log":"PATH"}` once the daemon listens, or
//! `{"error":"..."}` if it can't.
use anyhow::{Context, Result};
use serde_json::{Value, json};
use std::fs::File;
use std::io::{ErrorKind, Read, Write};
use std::os::fd::{AsFd, AsRawFd, RawFd};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::Duration;
use tokio::sync::Notify;

/// How long a daemon may take to go down. A session in a long evaluation would hold it up
/// for as long as that takes.
const DOWN_LIMIT: Duration = Duration::from_secs(3);

pub struct Owner {
    /// Where the owner reads the one line; None once it is written.
    answer: Option<File>,
    gone: Arc<Notify>,
}

impl Owner {
    /// Take stdin and stdout, which are the owner's, so that no actor and no process an
    /// actor starts reads or writes them. The owner is watched from here on, by a thread,
    /// so that a daemon still starting, or stuck, ends too.
    pub fn take() -> Result<Self> {
        let mut life = File::from(std::io::stdin().as_fd().try_clone_to_owned()?);
        let answer = File::from(std::io::stdout().as_fd().try_clone_to_owned()?);
        redirect(&File::open("/dev/null")?, libc::STDIN_FILENO)?;
        redirect(&std::io::stderr(), libc::STDOUT_FILENO)?;
        let gone = Arc::new(Notify::new());
        let notify = gone.clone();
        std::thread::spawn(move || {
            let mut ignored = [0u8; 64];
            loop {
                match life.read(&mut ignored) {
                    Ok(0) => break,
                    Ok(_) => {}
                    Err(error) if error.kind() == ErrorKind::Interrupted => {}
                    Err(_) => break,
                }
            }
            notify.notify_one();
            exit_in_time();
        });
        Ok(Self {
            answer: Some(answer),
            gone,
        })
    }

    /// Return once the owner is gone.
    pub async fn gone(&self) {
        self.gone.notified().await;
    }

    /// Write what the daemon says from here on to its log, and not to the owner's stderr,
    /// which may close before the daemon ends.
    pub fn log_to(&self, log: &Path) -> Result<()> {
        if let Some(dir) = log.parent() {
            std::fs::create_dir_all(dir).with_context(|| format!("creating {}", dir.display()))?;
        }
        let file = File::options()
            .create(true)
            .append(true)
            .open(log)
            .with_context(|| format!("opening the daemon's log {}", log.display()))?;
        redirect(&file, libc::STDOUT_FILENO)?;
        redirect(&file, libc::STDERR_FILENO)
    }

    pub fn listening(&mut self, port: u16, log: &Path) {
        self.tell(json!({ "port": port, "log": log.display().to_string() }));
    }

    /// The daemon can't start. Says nothing if it had.
    pub fn failed(&mut self, error: &anyhow::Error) {
        self.tell(json!({ "error": format!("{error:#}") }));
    }

    /// An owner that isn't there to read it is noticed by the thread above.
    fn tell(&mut self, answer: Value) {
        if let Some(mut out) = self.answer.take() {
            let _ = writeln!(out, "{answer}");
        }
    }
}

/// Let the daemon end by itself, and end it when that takes too long.
pub fn exit_in_time() {
    std::thread::spawn(|| {
        std::thread::sleep(DOWN_LIMIT);
        std::process::exit(0);
    });
}

/// Make the descriptor `to` mean what `from` does.
fn redirect(from: &impl AsRawFd, to: RawFd) -> Result<()> {
    // SAFETY: both are open descriptors, and `to` is one of the three standard ones, which
    // nothing here owns.
    match unsafe { libc::dup2(from.as_raw_fd(), to) } {
        -1 => Err(std::io::Error::last_os_error()).context("redirecting the daemon's output"),
        _ => Ok(()),
    }
}

/// `$XDG_STATE_HOME/theater-repl/PORT.log`, by default under ~/.local/state. One port is
/// one daemon's at a time, so two of them never share a log.
pub fn log_path(port: u16) -> Result<PathBuf> {
    let state = match std::env::var_os("XDG_STATE_HOME").filter(|dir| !dir.is_empty()) {
        Some(dir) => PathBuf::from(dir),
        None => PathBuf::from(std::env::var_os("HOME").context("no $HOME for the daemon's log")?)
            .join(".local/state"),
    };
    Ok(state.join(format!("theater-repl/{port}.log")))
}
