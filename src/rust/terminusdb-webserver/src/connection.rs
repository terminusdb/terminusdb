//! Closing a connection without losing the answer.
//!
//! An answer can be ready while the client still sends its request, as when the
//! body is over the limit. Closing the socket then resets the connection, and
//! the client can lose the answer. The socket therefore stays open for a short
//! time after the answer. Nothing more is read from it: what the client still
//! sends stays in the socket buffer of the kernel, which has a fixed size.

use std::future::Future;
use std::io;
use std::net::SocketAddr;
use std::os::fd::{BorrowedFd, OwnedFd};
use std::pin::Pin;
use std::sync::{mpsc, OnceLock};
use std::task::{ready, Context, Poll};
use std::time::{Duration, Instant};

use axum::serve::Listener;
use swipl::prelude::*;
use tokio::io::{AsyncRead, AsyncWrite, ReadBuf};
use tokio::net::{TcpListener, TcpStream};
use tokio::time::Sleep;

const HOLD: Duration = Duration::from_secs(1);

pub struct HoldingListener(pub TcpListener);

impl Listener for HoldingListener {
    type Io = HoldingStream;
    type Addr = SocketAddr;

    async fn accept(&mut self) -> (HoldingStream, SocketAddr) {
        let (stream, address) = Listener::accept(&mut self.0).await;
        // The end of an answer in chunks is a small write of its own. The kernel
        // would hold it back until the client acknowledges the part before it,
        // and a client waits about 40 ms with that.
        if let Err(e) = stream.set_nodelay(true) {
            crate::log::log_warning(format!(
                "[terminusdb-webserver] answers to {} can end late: {}",
                address, e
            ));
        }
        let stream = HoldingStream {
            stream,
            closing: None,
        };
        (stream, address)
    }

    fn local_addr(&self) -> io::Result<SocketAddr> {
        self.0.local_addr()
    }
}

/// A connection that ends its own side first, and closes when the client has
/// ended the other side or after `HOLD`.
pub struct HoldingStream {
    stream: TcpStream,
    closing: Option<Pin<Box<Sleep>>>,
}

impl AsyncRead for HoldingStream {
    fn poll_read(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<io::Result<()>> {
        Pin::new(&mut self.stream).poll_read(cx, buf)
    }
}

impl AsyncWrite for HoldingStream {
    fn poll_write(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<io::Result<usize>> {
        Pin::new(&mut self.stream).poll_write(cx, buf)
    }

    fn poll_write_vectored(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        bufs: &[io::IoSlice<'_>],
    ) -> Poll<io::Result<usize>> {
        Pin::new(&mut self.stream).poll_write_vectored(cx, bufs)
    }

    fn is_write_vectored(&self) -> bool {
        self.stream.is_write_vectored()
    }

    fn poll_flush(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
        Pin::new(&mut self.stream).poll_flush(cx)
    }

    fn poll_shutdown(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
        if self.closing.is_none() {
            ready!(Pin::new(&mut self.stream).poll_shutdown(cx))?;
            self.closing = Some(Box::pin(tokio::time::sleep(HOLD)));
        }
        let mut byte = [0_u8; 1];
        match self.stream.poll_peek(cx, &mut ReadBuf::new(&mut byte)) {
            Poll::Ready(Ok(0)) | Poll::Ready(Err(_)) => Poll::Ready(Ok(())),
            Poll::Ready(Ok(_)) | Poll::Pending => match &mut self.closing {
                Some(timer) => timer.as_mut().poll(cx).map(Ok),
                None => Poll::Ready(Ok(())),
            },
        }
    }
}

/// Keeps the connection of a socket open for `HOLD` after its owner closes it.
fn hold_connection(socket: BorrowedFd<'_>) -> io::Result<()> {
    static HELD: OnceLock<mpsc::Sender<(Instant, OwnedFd)>> = OnceLock::new();
    let held = HELD.get_or_init(|| {
        let (sender, receiver) = mpsc::channel::<(Instant, OwnedFd)>();
        std::thread::spawn(move || {
            for (until, socket) in receiver {
                std::thread::sleep(until.saturating_duration_since(Instant::now()));
                drop(socket);
            }
        });
        sender
    });
    let socket = socket.try_clone_to_owned()?;
    // The receiver lives as long as the process.
    let _ = held.send((Instant::now() + HOLD, socket));
    Ok(())
}

predicates! {
    /// appserver_hold_connection(+File_No)
    ///
    /// Keeps the connection of an open socket for a short time after the socket
    /// is closed, without reading from it.
    #[module("$appserver")]
    semidet fn appserver_hold_connection(context, file_no) {
        let file_no: i64 = file_no.get_ex()?;
        let file_no = i32::try_from(file_no).map_err(|_| PrologError::Failure)?;
        if file_no < 0 {
            return Err(PrologError::Failure);
        }
        // SAFETY: the caller holds the stream of this descriptor, so it is open.
        let socket = unsafe { BorrowedFd::borrow_raw(file_no) };
        context.try_or_die_generic(hold_connection(socket))
    }
}

pub fn register() {
    register_appserver_hold_connection();
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::os::fd::AsFd;
    use tokio::io::{AsyncReadExt, AsyncWriteExt};

    async fn connected() -> (HoldingStream, TcpStream) {
        let mut listener = HoldingListener(TcpListener::bind("127.0.0.1:0").await.unwrap());
        let client = TcpStream::connect(listener.local_addr().unwrap());
        let ((server, _), client) = tokio::join!(listener.accept(), client);
        (server, client.unwrap())
    }

    #[tokio::test]
    async fn a_connection_sends_each_part_at_once() {
        let (server, _client) = connected().await;
        assert!(server.stream.nodelay().unwrap());
    }

    #[tokio::test]
    async fn a_client_that_still_sends_gets_the_answer() {
        let (mut server, mut client) = connected().await;
        client.write_all(b"first part").await.unwrap();
        server.write_all(b"refused").await.unwrap();
        let closing = tokio::spawn(async move { server.shutdown().await });

        let mut answer = String::new();
        client.read_to_string(&mut answer).await.unwrap();
        assert_eq!(answer, "refused");
        client.write_all(b"second part").await.unwrap();
        assert!(!closing.is_finished());
        closing.await.unwrap().unwrap();
    }

    #[tokio::test]
    async fn a_client_that_hangs_up_is_not_waited_for() {
        let (mut server, client) = connected().await;
        drop(client);
        tokio::time::timeout(HOLD / 2, server.shutdown())
            .await
            .expect("closes at once")
            .unwrap();
    }

    #[test]
    fn a_held_connection_closes_after_its_time() {
        use std::io::{Read, Write};
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let mut client = std::net::TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        let (mut server, _) = listener.accept().unwrap();
        server.write_all(b"refused").unwrap();
        hold_connection(server.as_fd()).unwrap();
        drop(server);

        let start = Instant::now();
        client.write_all(b"second part").unwrap();
        let mut answer = [0_u8; 7];
        client.read_exact(&mut answer).unwrap();
        assert_eq!(&answer, b"refused");
        let _ = client.read(&mut answer);
        assert!(start.elapsed() > HOLD / 2);
    }
}
