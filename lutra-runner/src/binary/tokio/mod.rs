//! LTDS duplex sessions. Each direction has one header and ends with EOS.
//! RPC cancellation poisons the client session; create a new connection to retry.
mod client;
mod server;

pub use client::Client;
pub use server::Server;

/// Serve one session of `runner` over this process's stdin and stdout.
///
/// Use this to implement a runner executable that can be spawned by the Lutra
/// CLI with an `exec:` runner URL. Stdout carries the binary protocol, so the
/// process must not write anything else to it. Use stderr for logging.
pub async fn serve_stdio<R: crate::Run>(runner: &R) -> Result<(), std::io::Error> {
    let stream = ::tokio::io::join(::tokio::io::stdin(), ::tokio::io::stdout());
    Server::new(stream, runner).run().await
}

fn stream_error(error: impl std::fmt::Display) -> std::io::Error {
    std::io::Error::new(std::io::ErrorKind::InvalidData, error.to_string())
}
