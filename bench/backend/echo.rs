use std::io;
use std::os::fd::FromRawFd;
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpStream;

async fn echo(mut socket: TcpStream) -> io::Result<()> {
    let mut data = [0u8; 1];
    while socket.read(&mut data).await? == 1 {
        socket.write_all(&data).await?;
    }
    Ok(())
}

fn main() -> io::Result<()> {
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_io()
        .build()?;
    runtime.block_on(async {
        let mut tasks = vec![];
        for arg in std::env::args().skip(1) {
            // The harness hands each connected descriptor to this process exactly once.
            let stream = unsafe { std::net::TcpStream::from_raw_fd(arg.parse().unwrap()) };
            stream.set_nonblocking(true)?;
            tasks.push(tokio::spawn(echo(TcpStream::from_std(stream)?)));
        }
        for task in tasks {
            task.await??;
        }
        Ok(())
    })
}
