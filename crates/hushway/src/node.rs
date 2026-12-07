//! 1 つの UDP ソケットで複数の QUIC 接続を待ち受け・接続する駆動部（設計書 9.10）。
//!
//! 受け取ったデータグラムは宛先の接続 ID で接続に振り分ける。認証（[`crate::auth`]）は
//! クライアントの双方向ストリーム 0 で行い、認証が済むまで他のストリームにデータが届いたら接続を切る。
//!
//! owl とのやり取りは [`Command`] と [`Event`] で行う（IPC の 9.9.4 に対応する）。
//! 通信の様子は [`Telemetry`] として流す。型の決まった値だけで、自由な文字列・Exporter の値・証明は含まない。
//! テレメトリは揮発性で、owl が受け取りきれなければ捨てる。

use std::fmt;
use std::io;
use std::net::SocketAddr;
use std::time::Duration;

use tokio::net::UdpSocket;
use tokio::sync::mpsc;
use tokio::time::{Instant, sleep_until};

use crate::auth::{
    Action, AuthFrame, AuthHandshake, AuthStatus, MAX_PROOF, PeerId, RejectReason, Role,
};
use crate::exporter::{self, Exporter};
use crate::frame::{self, FrameReader};
use crate::gossip::{GOSSIP_FRAME_MAX, GossipEntry, Heard, ManifestHash, Rumors};
use crate::outbox::Outbox;
use crate::retry::{self, RetryKey};
use crate::tls::{self, EphemeralIdentity, TlsError};

/// 認証に使うストリーム（クライアントが開く最初の双方向ストリーム）。
pub const AUTH_STREAM: u64 = 0;
/// クライアントが自分の告知を送るストリーム（クライアントが開く最初の単方向ストリーム）。
const CLIENT_GOSSIP_STREAM: u64 = 2;
/// サーバーが自分の告知を送るストリーム（サーバーが開く最初の単方向ストリーム）。
const SERVER_GOSSIP_STREAM: u64 = 3;
/// ストリームの優先度（小さいほど先）。認証 ＞ Gossip（9.11.5）。
const AUTH_URGENCY: u8 = 0;
const GOSSIP_URGENCY: u8 = 5;
/// 認証のフレームの中身の上限（種類の 1 バイト＋証明）。
const AUTH_FRAME_MAX: usize = 1 + MAX_PROOF;
/// 同時に持つ接続の上限。LAN の端末の数に十分な値。
const MAX_CONNECTIONS: usize = 64;
/// 送るデータグラムの大きさ。
const MAX_DATAGRAM: usize = 1350;
/// 新しい接続を受け付ける Initial パケットの最小の大きさ（RFC 9000 14.1。増幅攻撃を防ぐ）。
const MIN_INITIAL: usize = 1200;
/// 送信待ちの上限：認証は数フレーム分、Gossip は相手が読まずに溜まる量の上限。
const AUTH_OUTBOX: usize = 4 * (AUTH_FRAME_MAX + 4);
const GOSSIP_OUTBOX: usize = 64 * 1024;
/// owl との通り道の容量。
const CHANNEL: usize = 256;
/// 認証の失敗で接続を閉じるときのアプリケーションのエラーコード。
const CLOSE_AUTH: u64 = 1;

/// この端末の中での接続の番号（QUIC の接続 ID とは別の、外に出してよい値）。
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ConnId(pub u64);

/// owl から駆動部への指示。
#[derive(Debug)]
pub enum Command {
    /// 相手に接続する
    Connect(SocketAddr),
    /// owl が作った証明
    AuthProof {
        /// 接続
        conn: ConnId,
        /// 証明
        proof: Vec<u8>,
    },
    /// owl がこの端末を証明できないので認証を断る（接続を切る）
    Decline {
        /// 接続
        conn: ConnId,
    },
    /// 相手の証明に対する owl の判定
    PeerVerdict {
        /// 接続
        conn: ConnId,
        /// 受け入れるか
        accepted: bool,
    },
    /// 自端末の Manifest が更新された。認証済みの端末に告知する（9.11.2）
    Announce {
        /// Manifest の番号
        seq: u64,
        /// Manifest の `ObjectHash`
        hash: ManifestHash,
    },
}

/// 駆動部から owl への知らせ。
#[derive(Debug)]
pub enum Event {
    /// 証明を求める
    AuthChallenge {
        /// 接続
        conn: ConnId,
        /// この接続の Exporter の値
        exporter: Exporter,
        /// この接続での自分の役割
        role: Role,
        /// 相手が名乗る Peer ID
        claimed: PeerId,
    },
    /// 相手の証明を判定してほしい
    PeerProof {
        /// 接続
        conn: ConnId,
        /// 相手の証明
        proof: Vec<u8>,
    },
    /// 双方が受け入れた
    Authenticated {
        /// 接続
        conn: ConnId,
        /// 相手
        peer: PeerId,
    },
    /// 接続が閉じた
    Closed {
        /// 接続
        conn: ConnId,
    },
    /// 他の端末の Manifest の更新を告知された。同期の要否は owl が決める（9.11.2）
    ManifestAnnounced {
        /// 告知を届けた接続
        conn: ConnId,
        /// Manifest を更新した端末
        origin: PeerId,
        /// Manifest の番号
        seq: u64,
        /// Manifest の `ObjectHash`
        hash: ManifestHash,
    },
    /// 通信の様子（揮発性）
    Telemetry(Telemetry),
}

/// 通信の様子。owl の画面に流すためのもので、保存しない。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Telemetry {
    /// 待受を始めた
    Listening {
        /// 待ち受けるアドレス
        addr: SocketAddr,
    },
    /// 接続を始めた
    Dialing {
        /// 接続
        conn: ConnId,
        /// 相手のアドレス
        to: SocketAddr,
    },
    /// 接続を受け付けた
    Incoming {
        /// 接続
        conn: ConnId,
        /// 相手のアドレス
        from: SocketAddr,
    },
    /// 接続を始められなかった
    DialFailed {
        /// 相手のアドレス
        to: SocketAddr,
    },
    /// 接続の数が上限に達しているので受け付けなかった
    TooManyConnections {
        /// 相手のアドレス
        from: SocketAddr,
    },
    /// QUIC と TLS のハンドシェイクが終わった
    Established {
        /// 接続
        conn: ConnId,
        /// 役割
        role: Role,
    },
    /// 認証が済んだ
    Authenticated {
        /// 接続
        conn: ConnId,
        /// 相手
        peer: PeerId,
    },
    /// 認証を拒否した、または拒否された
    AuthRejected {
        /// 接続
        conn: ConnId,
        /// 理由の種類
        reason: RejectReason,
    },
    /// 認証の前に他のストリームが使われたので接続を切った
    StreamRefused {
        /// 接続
        conn: ConnId,
        /// ストリーム
        stream: u64,
    },
    /// 接続が閉じた
    Closed {
        /// 接続
        conn: ConnId,
    },
    /// 自端末の Manifest の更新を告知した
    Announced {
        /// Manifest の番号
        seq: u64,
        /// 直接知らせた端末の数
        peers: usize,
    },
    /// 他の端末の Manifest の更新を告知された
    GossipHeard {
        /// 告知を届けた接続
        conn: ConnId,
        /// Manifest を更新した端末
        origin: PeerId,
        /// Manifest の番号
        seq: u64,
    },
    /// 読めない告知が届いたので接続を切った
    GossipRefused {
        /// 接続
        conn: ConnId,
    },
    /// ストリームの窓に収まらず送れなかったので接続を切った（相手が読まない）
    StreamBlocked {
        /// 接続
        conn: ConnId,
        /// ストリーム
        stream: u64,
    },
    /// データグラムを送れなかった（LAN から外れたときなど）
    SendFailed {
        /// 失敗の種類
        kind: io::ErrorKind,
    },
    /// データグラムを受け取れなかった
    ReceiveFailed {
        /// 失敗の種類
        kind: io::ErrorKind,
    },
}

/// 駆動部を始められない。
#[derive(Debug)]
pub enum NodeError {
    /// ソケットを開けなかった
    Io(io::Error),
    /// TLS の身元・設定を作れなかった
    Tls(TlsError),
}

impl fmt::Display for NodeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(e) => write!(f, "socket: {e}"),
            Self::Tls(e) => write!(f, "{e}"),
        }
    }
}

impl std::error::Error for NodeError {}

impl From<io::Error> for NodeError {
    fn from(e: io::Error) -> Self {
        Self::Io(e)
    }
}

impl From<TlsError> for NodeError {
    fn from(e: TlsError) -> Self {
        Self::Tls(e)
    }
}

/// 走っている駆動部。`commands` をすべて手放すと止まる。
#[derive(Debug)]
pub struct Node {
    /// 待ち受けているアドレス
    pub addr: SocketAddr,
    /// owl からの指示の入口
    pub commands: mpsc::Sender<Command>,
    /// owl への知らせ
    pub events: mpsc::Receiver<Event>,
}

/// ソケットを開き、使い捨ての TLS の身元を作って駆動部を始める。tokio のランタイムの中で呼ぶ。
///
/// # Errors
///
/// ソケットを開けないとき、TLS の身元・設定を作れないとき。
pub async fn start(local: PeerId, bind: SocketAddr) -> Result<Node, NodeError> {
    let socket = UdpSocket::bind(bind).await?;
    let addr = socket.local_addr()?;
    let identity = EphemeralIdentity::generate()?;
    let retry_key = RetryKey::generate().map_err(TlsError::from)?;
    let (commands, inbox) = mpsc::channel(CHANNEL);
    let (outbox, events) = mpsc::channel(CHANNEL);
    let driver = Driver {
        socket,
        addr,
        local,
        server: tls::server_config(&identity)?,
        client: tls::client_config()?,
        conns: Vec::new(),
        next: 0,
        rumors: Rumors::new(local),
        retry_key,
        epoch: Instant::now(),
        retries: Vec::new(),
        pending: vec![Event::Telemetry(Telemetry::Listening { addr })],
        outbox,
    };
    drop(tokio::spawn(driver.run(inbox)));
    Ok(Node { addr, commands, events })
}

/// 一つの接続。
struct Conn {
    id: ConnId,
    /// 自分が選んだ接続 ID（相手から届くパケットの宛先。待ち受けた側では Retry で渡した値）
    scid: Vec<u8>,
    quic: quiche::Connection,
    role: Role,
    auth: AuthHandshake,
    reader: FrameReader,
    started: bool,
    peer: Option<PeerId>,
    gossip_reader: FrameReader,
    /// 自分の告知のストリームを開いたか（認証の後に一度だけ）
    gossip_open: bool,
    /// 流量制御で書けなかった残り
    auth_out: Outbox,
    gossip_out: Outbox,
}

impl Conn {
    fn routes(&self, dcid: &[u8]) -> bool {
        self.scid == dcid
    }

    /// 自分の告知を送るストリームと、相手の告知が届くストリーム。
    const fn gossip_streams(&self) -> (u64, u64) {
        match self.role {
            Role::Client => (CLIENT_GOSSIP_STREAM, SERVER_GOSSIP_STREAM),
            Role::Server => (SERVER_GOSSIP_STREAM, CLIENT_GOSSIP_STREAM),
        }
    }

    fn is_authenticated(&self) -> bool {
        self.auth.status() == AuthStatus::Authenticated
    }

    /// ハンドシェイクの後の認証を進め、届いたストリームを読む。届いた告知は `heard` に足す。
    fn drive(&mut self, out: &mut Vec<Event>, heard: &mut Vec<(ConnId, GossipEntry)>) {
        if self.quic.is_closed() || self.quic.is_draining() || !self.quic.is_established() {
            return;
        }
        if !self.started {
            self.started = true;
            out.push(Event::Telemetry(Telemetry::Established { conn: self.id, role: self.role }));
            let _ignored = self
                .quic
                .stream_priority(AUTH_STREAM, AUTH_URGENCY, false);
            let actions = self.auth.start();
            self.apply(actions, out);
        }
        if !self.pump(AUTH_STREAM, out) || !self.pump(self.gossip_streams().0, out) {
            return;
        }
        let readable: Vec<u64> = self.quic.readable().collect();
        for stream in readable {
            if stream == AUTH_STREAM {
                self.read_auth(out);
            } else if stream == self.gossip_streams().1 {
                // 相手が先に認証を終えて送った告知は、こちらの認証が済むまで読まずに置く（量は流量制御で限られる）
                if self.is_authenticated() && !self.read_gossip(out, heard) {
                    return;
                }
            } else if self.is_authenticated() {
                // ponytail: 認証後の他のストリーム（転送）はまだ扱わないので読み捨てる
                let _ignored = self
                    .quic
                    .stream_shutdown(stream, quiche::Shutdown::Read, 0);
            } else {
                out.push(Event::Telemetry(Telemetry::StreamRefused { conn: self.id, stream }));
                self.abort();
                return;
            }
        }
    }

    fn read_auth(&mut self, out: &mut Vec<Event>) {
        let mut buf = [0_u8; 4096];
        while let Ok((len, _fin)) = self.quic.stream_recv(AUTH_STREAM, &mut buf) {
            let frames = self
                .reader
                .push(buf.get(..len).unwrap_or_default());
            let decoded: Result<Vec<AuthFrame>, ()> = frames.map_err(drop).and_then(|frames| {
                frames
                    .iter()
                    .map(|f| AuthFrame::decode(f).map_err(drop))
                    .collect()
            });
            let Ok(decoded) = decoded else {
                self.reject(RejectReason::ProtocolViolation, out);
                return;
            };
            for frame in decoded {
                let actions = self.auth.on_frame(frame);
                self.apply(actions, out);
            }
        }
    }

    /// 相手の告知を読む。読めない告知が届いたら接続を切って `false`。
    fn read_gossip(
        &mut self,
        out: &mut Vec<Event>,
        heard: &mut Vec<(ConnId, GossipEntry)>,
    ) -> bool {
        let stream = self.gossip_streams().1;
        let mut buf = [0_u8; 4096];
        while let Ok((len, _fin)) = self.quic.stream_recv(stream, &mut buf) {
            let entries: Result<Vec<GossipEntry>, ()> = self
                .gossip_reader
                .push(buf.get(..len).unwrap_or_default())
                .map_err(drop)
                .and_then(|frames| {
                    frames
                        .iter()
                        .map(|f| GossipEntry::decode(f).map_err(drop))
                        .collect()
                });
            let Ok(entries) = entries else {
                out.push(Event::Telemetry(Telemetry::GossipRefused { conn: self.id }));
                self.abort();
                return false;
            };
            heard.extend(entries.into_iter().map(|e| (self.id, e)));
        }
        true
    }

    /// 自分の告知のストリームで告知を送る。
    fn send_gossip(&mut self, entry: &GossipEntry, out: &mut Vec<Event>) {
        let stream = self.gossip_streams().0;
        let _sent = self.send_framed(stream, &entry.encode(), GOSSIP_FRAME_MAX, out);
    }

    /// フレームにして送信待ちに足し、書けるだけ書く。残りは書けるようになってから送る。
    /// 相手が読まずに上限まで溜まったら接続を切って `false`。
    fn send_framed(&mut self, stream: u64, bytes: &[u8], max: usize, out: &mut Vec<Event>) -> bool {
        let queued =
            frame::encode(bytes, max).is_ok_and(|framed| self.outbox(stream).push(&framed).is_ok());
        if !queued {
            out.push(Event::Telemetry(Telemetry::StreamBlocked { conn: self.id, stream }));
            self.abort();
            return false;
        }
        self.pump(stream, out)
    }

    /// 送信待ちを書けるだけ書く。ストリームが使えなくなっていたら接続を切って `false`。
    fn pump(&mut self, stream: u64, out: &mut Vec<Event>) -> bool {
        let Self { quic, auth_out, gossip_out, .. } = self;
        let outbox = if stream == AUTH_STREAM { auth_out } else { gossip_out };
        if outbox
            .pump(|bytes| quic.stream_send(stream, bytes, false))
            .is_ok()
        {
            return true;
        }
        out.push(Event::Telemetry(Telemetry::StreamBlocked { conn: self.id, stream }));
        self.abort();
        false
    }

    const fn outbox(&mut self, stream: u64) -> &mut Outbox {
        if stream == AUTH_STREAM {
            &mut self.auth_out
        } else {
            &mut self.gossip_out
        }
    }

    /// 状態機械の求める動作を行う。
    fn apply(&mut self, actions: Vec<Action>, out: &mut Vec<Event>) {
        for action in actions {
            match action {
                Action::Send(frame) => {
                    // 認証のフレームは小さく、ストリームの窓に必ず収まる。収まらなければ続けない
                    if !self.send_framed(AUTH_STREAM, &frame.encode(), AUTH_FRAME_MAX, out) {
                        return;
                    }
                },
                Action::Challenge { claimed } => {
                    self.peer = Some(claimed);
                    let Ok(exporter) = exporter::peer_auth_exporter(&mut self.quic) else {
                        self.abort();
                        return;
                    };
                    out.push(Event::AuthChallenge {
                        conn: self.id,
                        exporter,
                        role: self.role,
                        claimed,
                    });
                },
                Action::PeerProof(proof) => out.push(Event::PeerProof { conn: self.id, proof }),
                Action::Authenticated => {
                    if let Some(peer) = self.peer {
                        out.push(Event::Telemetry(Telemetry::Authenticated {
                            conn: self.id,
                            peer,
                        }));
                        out.push(Event::Authenticated { conn: self.id, peer });
                    }
                },
                Action::Reject(reason) => self.reject(reason, out),
            }
        }
    }

    fn reject(&mut self, reason: RejectReason, out: &mut Vec<Event>) {
        out.push(Event::Telemetry(Telemetry::AuthRejected { conn: self.id, reason }));
        self.abort();
    }

    fn abort(&mut self) {
        let _ignored = self.quic.close(true, CLOSE_AUTH, b"");
    }
}

/// 駆動部の状態。
struct Driver {
    socket: UdpSocket,
    addr: SocketAddr,
    local: PeerId,
    server: quiche::Config,
    client: quiche::Config,
    // ponytail: 接続の検索は線形。LAN の端末の数（MAX_CONNECTIONS）なら十分速い
    conns: Vec<Conn>,
    next: u64,
    rumors: Rumors,
    /// Retry のトークンの鍵（起動ごとの使い捨て）と、トークンの時刻の起点
    retry_key: RetryKey,
    epoch: Instant,
    /// 送る Retry（状態を持たずに答える）
    retries: Vec<(Vec<u8>, SocketAddr)>,
    pending: Vec<Event>,
    outbox: mpsc::Sender<Event>,
}

/// 駆動部を起こしたもの。
enum Wake {
    Datagram(io::Result<(usize, SocketAddr)>),
    Command(Option<Command>),
    Timer,
}

impl Driver {
    async fn run(mut self, mut inbox: mpsc::Receiver<Command>) {
        let mut buf = vec![0_u8; 65535];
        while self.deliver().await {
            let deadline = self
                .conns
                .iter()
                .filter_map(|c| c.quic.timeout())
                .min()
                .unwrap_or(Duration::from_secs(60));
            let wake = tokio::select! {
                received = self.socket.recv_from(&mut buf) => Wake::Datagram(received),
                command = inbox.recv() => Wake::Command(command),
                () = sleep_until(Instant::now() + deadline) => Wake::Timer,
            };
            match wake {
                Wake::Datagram(Ok((len, from))) => {
                    self.receive(buf.get_mut(..len).unwrap_or_default(), from);
                },
                Wake::Datagram(Err(e)) => {
                    // Windows では ICMP の到達不能がここに届く。駆動は止めない
                    self.telemetry(Telemetry::ReceiveFailed { kind: e.kind() });
                },
                Wake::Command(Some(command)) => self.command(command),
                Wake::Command(None) => return,
                Wake::Timer => self
                    .conns
                    .iter_mut()
                    .for_each(|c| c.quic.on_timeout()),
            }
            let mut heard = Vec::new();
            for conn in &mut self.conns {
                conn.drive(&mut self.pending, &mut heard);
            }
            self.gossip(heard);
            self.flush().await;
            for gone in self.conns.extract_if(.., |c| c.quic.is_closed()) {
                self.pending
                    .push(Event::Telemetry(Telemetry::Closed { conn: gone.id }));
                self.pending.push(Event::Closed { conn: gone.id });
            }
        }
    }

    /// 溜まった知らせを owl に渡す。owl がいなくなったら `false`。
    async fn deliver(&mut self) -> bool {
        for event in self.pending.drain(..) {
            let delivered = match event {
                // 画面に流すだけなので、owl が受け取りきれなければ捨てる
                Event::Telemetry(_) => !matches!(
                    self.outbox.try_send(event),
                    Err(mpsc::error::TrySendError::Closed(_))
                ),
                _ => self.outbox.send(event).await.is_ok(),
            };
            if !delivered {
                return false;
            }
        }
        true
    }

    /// 認証が済んだ接続に知っている告知を送り、届いた告知を判断して owl に知らせ、中継する。
    fn gossip(&mut self, heard: Vec<(ConnId, GossipEntry)>) {
        let known = self.rumors.known();
        for conn in &mut self.conns {
            if conn.is_authenticated() && !conn.gossip_open {
                conn.gossip_open = true;
                let own = conn.gossip_streams().0;
                let _ignored = conn
                    .quic
                    .stream_priority(own, GOSSIP_URGENCY, true);
                for entry in &known {
                    conn.send_gossip(entry, &mut self.pending);
                }
            }
        }
        for (from, entry) in heard {
            let Some(sender) = self
                .conns
                .iter()
                .find(|c| c.id == from && c.is_authenticated())
                .and_then(|c| c.peer)
            else {
                continue;
            };
            let verdict = self.rumors.hear(sender, entry.clone());
            if verdict == Heard::Ignored {
                continue;
            }
            self.pending
                .push(Event::Telemetry(Telemetry::GossipHeard {
                    conn: from,
                    origin: entry.origin,
                    seq: entry.seq,
                }));
            if verdict == Heard::NotifyAndRelay {
                self.conns
                    .iter_mut()
                    .filter(|c| c.id != from && c.gossip_open)
                    .for_each(|c| c.send_gossip(&entry, &mut self.pending));
            }
            self.pending.push(Event::ManifestAnnounced {
                conn: from,
                origin: entry.origin,
                seq: entry.seq,
                hash: entry.hash,
            });
        }
    }

    fn telemetry(&mut self, telemetry: Telemetry) {
        self.pending.push(Event::Telemetry(telemetry));
    }

    fn receive(&mut self, datagram: &mut [u8], from: SocketAddr) {
        let Ok(header) = quiche::Header::from_slice(datagram, quiche::MAX_CONN_ID_LEN) else {
            return;
        };
        let opens = header.ty == quiche::Type::Initial
            && datagram.len() >= MIN_INITIAL
            && quiche::version_is_supported(header.version);
        let index = match self
            .conns
            .iter()
            .position(|c| c.routes(&header.dcid))
        {
            Some(index) => index,
            // ponytail: 版の交渉（Version Negotiation）は省く。LAN の hushway 同士だけが相手
            None if opens => match self.admit(&header, from) {
                Some(index) => index,
                None => return,
            },
            None => return,
        };
        let to = self.addr;
        if let Some(conn) = self.conns.get_mut(index) {
            // 受け取りの失敗は接続の状態に表れ、閉じれば知らせる
            let _ignored = conn
                .quic
                .recv(datagram, quiche::RecvInfo { from, to });
        }
    }

    /// トークンのない Initial には Retry で答え、接続の状態を持たない。送信元を確かめられた Initial だけ受け付ける
    /// （RFC 9000 8.1.2。送信元を偽った Initial で接続の枠を使い切らせない）。
    fn admit(&mut self, header: &quiche::Header<'_>, from: SocketAddr) -> Option<usize> {
        let now = self.epoch.elapsed();
        match header.token.as_deref() {
            None | Some([]) => {
                self.retry(header, from, now);
                None
            },
            Some(token) => {
                // 偽造・別のアドレス・期限切れのトークンには答えない
                let odcid = retry::validate(&self.retry_key, now, from, token, &header.dcid)?;
                self.accept(header.dcid.to_vec(), &odcid, from)
            },
        }
    }

    fn retry(&mut self, header: &quiche::Header<'_>, from: SocketAddr, now: Duration) {
        let Some(scid) = fresh_scid() else {
            return;
        };
        let Some(token) = retry::mint(&self.retry_key, now, from, &header.dcid, &scid) else {
            return;
        };
        let mut packet = vec![0_u8; MAX_DATAGRAM];
        if let Ok(len) = quiche::retry(
            &header.scid,
            &header.dcid,
            &quiche::ConnectionId::from_ref(&scid),
            &token,
            header.version,
            &mut packet,
        ) {
            packet.truncate(len);
            self.retries.push((packet, from));
        }
    }

    fn accept(&mut self, scid: Vec<u8>, odcid: &[u8], from: SocketAddr) -> Option<usize> {
        if self.conns.len() >= MAX_CONNECTIONS {
            self.telemetry(Telemetry::TooManyConnections { from });
            return None;
        }
        let quic = quiche::accept(
            &quiche::ConnectionId::from_ref(&scid),
            Some(&quiche::ConnectionId::from_ref(odcid)),
            self.addr,
            from,
            &mut self.server,
        )
        .ok()?;
        let id = self.add(scid, quic, Role::Server);
        self.telemetry(Telemetry::Incoming { conn: id, from });
        Some(self.conns.len().saturating_sub(1))
    }

    fn command(&mut self, command: Command) {
        match command {
            Command::Connect(to) => {
                let quic = (self.conns.len() < MAX_CONNECTIONS)
                    .then(fresh_scid)
                    .flatten()
                    .and_then(|scid| {
                        let id = quiche::ConnectionId::from_ref(&scid);
                        quiche::connect(None, &id, self.addr, to, &mut self.client)
                            .ok()
                            .map(|quic| (scid, quic))
                    });
                match quic {
                    Some((scid, quic)) => {
                        let id = self.add(scid, quic, Role::Client);
                        self.telemetry(Telemetry::Dialing { conn: id, to });
                    },
                    None => self.telemetry(Telemetry::DialFailed { to }),
                }
            },
            Command::AuthProof { conn, proof } => {
                if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn) {
                    let actions = c.auth.on_local_proof(proof);
                    c.apply(actions, &mut self.pending);
                }
            },
            Command::Decline { conn } => {
                if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn) {
                    let actions = c.auth.on_local_decline();
                    c.apply(actions, &mut self.pending);
                }
            },
            Command::PeerVerdict { conn, accepted } => {
                if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn) {
                    let actions = c.auth.on_local_verdict(accepted);
                    c.apply(actions, &mut self.pending);
                }
            },
            Command::Announce { seq, hash } => {
                let entry = self.rumors.announce(seq, hash);
                let mut peers = 0;
                for conn in self.conns.iter_mut().filter(|c| c.gossip_open) {
                    conn.send_gossip(&entry, &mut self.pending);
                    peers += 1;
                }
                self.telemetry(Telemetry::Announced { seq, peers });
            },
        }
    }

    fn add(&mut self, scid: Vec<u8>, quic: quiche::Connection, role: Role) -> ConnId {
        let id = ConnId(self.next);
        self.next += 1;
        self.conns.push(Conn {
            id,
            scid,
            quic,
            role,
            auth: AuthHandshake::new(role, self.local),
            reader: FrameReader::new(AUTH_FRAME_MAX),
            started: false,
            peer: None,
            gossip_reader: FrameReader::new(GOSSIP_FRAME_MAX),
            gossip_open: false,
            auth_out: Outbox::new(AUTH_OUTBOX),
            gossip_out: Outbox::new(GOSSIP_OUTBOX),
        });
        id
    }

    /// 各接続の送れるだけのデータグラムを送る。
    async fn flush(&mut self) {
        for (packet, to) in self.retries.drain(..) {
            if let Err(e) = self.socket.send_to(&packet, to).await {
                self.pending
                    .push(Event::Telemetry(Telemetry::SendFailed { kind: e.kind() }));
            }
        }
        let mut packet = [0_u8; MAX_DATAGRAM];
        for conn in &mut self.conns {
            // ponytail: ペーシング（SendInfo::at）は使わず即座に送る。転送の帯域制御で入れる
            while let Ok((len, info)) = conn.quic.send(&mut packet) {
                let datagram = packet.get(..len).unwrap_or_default();
                if let Err(e) = self.socket.send_to(datagram, info.to).await {
                    self.pending
                        .push(Event::Telemetry(Telemetry::SendFailed { kind: e.kind() }));
                    break;
                }
            }
        }
    }
}

/// 推測できない接続 ID を作る。
fn fresh_scid() -> Option<Vec<u8>> {
    let mut id = vec![0_u8; quiche::MAX_CONN_ID_LEN];
    boring::rand::rand_bytes(&mut id).ok()?;
    Some(id)
}
