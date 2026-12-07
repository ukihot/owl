//! hushway：owl serve の子プロセスとして動く QUIC の通信路（設計書 9.9）。
//!
//! 起動のしかた：`hushway --pipe <名前>`。標準入力の 1 行目でセッショントークン（16 進 64 文字）を受け取る
//! （コマンドライン引数・環境変数には置かない）。owl が作った IPC の口に接続し、owl が閉じたら終わる。
//! Windows では `<名前>-up`（hushway → owl）と `<名前>-down`（owl → hushway）の 2 本の Named Pipe、
//! Unix では `<名前>` の Unix Domain Socket を使う。ログは出さない。

use std::io::BufRead;
use std::process::ExitCode;

use hushway::ipc::{self, IpcError, SessionToken};

/// 起動の引数・トークンが読めない。
const USAGE: u8 = 2;
/// IPC の失敗（owl に知らせられない）。
const FAILED: u8 = 1;

fn main() -> ExitCode {
    let mut args = std::env::args().skip(1);
    let (Some("--pipe"), Some(pipe), None) = (args.next().as_deref(), args.next(), args.next())
    else {
        return ExitCode::from(USAGE);
    };
    let mut line = String::new();
    if std::io::stdin()
        .lock()
        .read_line(&mut line)
        .is_err()
    {
        return ExitCode::from(USAGE);
    }
    let token = SessionToken::from_hex(line.trim_end());
    zeroize::Zeroize::zeroize(&mut line);
    let Some(token) = token else {
        return ExitCode::from(USAGE);
    };
    let Ok(runtime) = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
    else {
        return ExitCode::from(FAILED);
    };
    match runtime.block_on(run(&pipe, token)) {
        Ok(()) => ExitCode::SUCCESS,
        Err(_) => ExitCode::from(FAILED),
    }
}

#[cfg(windows)]
async fn run(pipe: &str, token: SessionToken) -> Result<(), IpcError> {
    use tokio::net::windows::named_pipe::ClientOptions;
    let up = ClientOptions::new()
        .read(false)
        .write(true)
        .open(format!("{pipe}-up"))?;
    let down = ClientOptions::new()
        .read(true)
        .write(false)
        .open(format!("{pipe}-down"))?;
    ipc::serve(down, up, token).await
}

#[cfg(unix)]
async fn run(pipe: &str, token: SessionToken) -> Result<(), IpcError> {
    let (reader, writer) = tokio::net::UnixStream::connect(pipe)
        .await?
        .into_split();
    ipc::serve(reader, writer, token).await
}
