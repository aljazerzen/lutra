//! Runner that spawns a subprocess and talks to it over its stdin and stdout.

use std::process::{ExitStatus, Stdio};
use std::time::Duration;

use lutra_bin::{rr, string, vec};
use lutra_runner::{Run, binary, proto};
use tokio::io::Join;
use tokio::process::{Child, ChildStdin, ChildStdout};

pub(crate) struct ExecClient {
    program: String,
    client: binary::tokio::Client<Join<ChildStdout, ChildStdin>>,
    child: tokio::sync::Mutex<Child>,
}

impl ExecClient {
    /// Spawns the runner process.
    ///
    /// Must be called within a tokio runtime context.
    pub(crate) fn spawn(argv: &[String]) -> anyhow::Result<Self> {
        let (program, args) = argv
            .split_first()
            .ok_or_else(|| anyhow::anyhow!("exec: runner requires a command"))?;

        let mut child = tokio::process::Command::new(program)
            .args(args)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .map_err(|e| anyhow::anyhow!("failed to spawn runner `{program}`: {e}"))?;

        let stdin = child.stdin.take().unwrap();
        let stdout = child.stdout.take().unwrap();
        Ok(ExecClient {
            program: program.clone(),
            client: binary::tokio::Client::new(tokio::io::join(stdout, stdin)),
            child: tokio::sync::Mutex::new(child),
        })
    }

    /// Ends the session and waits for the runner process to exit.
    async fn shutdown_and_wait(&self) -> Result<(), proto::Error> {
        let res = self.client.shutdown_stream().await;
        let res = self.with_exit_status(res).await;

        let status = self.child.lock().await.wait().await.map_err(error)?;
        res?;
        if !status.success() {
            return Err(error(self.exited_with(status)));
        }
        Ok(())
    }

    /// If the runner process has exited with an error, mention that in the error.
    ///
    /// A failed exchange is often caused by the runner process exiting.
    async fn with_exit_status<T>(&self, res: Result<T, proto::Error>) -> Result<T, proto::Error> {
        let Err(mut err) = res else {
            return res;
        };

        // The process closes its stdout slightly before it can be reaped,
        // so give it a moment to finish exiting.
        let mut child = self.child.lock().await;
        let status = match child.try_wait() {
            Ok(Some(status)) => Some(status),
            Ok(None) => tokio::time::timeout(Duration::from_millis(20), child.wait())
                .await
                .ok()
                .and_then(|r| r.ok()),
            Err(_) => None,
        };
        if let Some(status) = status.filter(|s| !s.success()) {
            err.display = format!("{} ({})", err.display, self.exited_with(status));
        }
        Err(err)
    }

    fn exited_with(&self, status: ExitStatus) -> String {
        format!("runner `{}` exited with {status}", self.program)
    }
}

impl Run for ExecClient {
    async fn prepare(&self, program: rr::Program) -> Result<u32, proto::Error> {
        self.with_exit_status(self.client.prepare(program).await)
            .await
    }

    async fn execute(&self, program_id: u32, input: &[u8]) -> Result<vec::Vec<u8>, proto::Error> {
        self.with_exit_status(self.client.execute(program_id, input).await)
            .await
    }

    async fn pull_schema(&self) -> Result<string::String, proto::Error> {
        self.with_exit_status(self.client.pull_schema().await).await
    }

    async fn release(&self, program_id: u32) -> Result<(), proto::Error> {
        self.with_exit_status(self.client.release(program_id).await)
            .await
    }

    async fn shutdown(&self) -> Result<(), proto::Error> {
        self.shutdown_and_wait().await
    }

    async fn get_externals(&self) -> Result<vec::Vec<string::String>, proto::Error> {
        self.with_exit_status(self.client.get_externals().await)
            .await
    }
}

fn error(e: impl std::fmt::Display) -> proto::Error {
    proto::Error {
        display: e.to_string(),
        code: None,
    }
}
