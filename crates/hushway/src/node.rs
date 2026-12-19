//! 1 つの UDP ソケットで複数の QUIC 接続を待ち受け・接続する駆動部（設計書 9.10）。
//!
//! 受け取ったデータグラムは宛先の接続 ID で接続に振り分ける。認証（[`crate::auth`]）は
//! クライアントの双方向ストリーム 0 で行う。告知は認証が済むまで読まずに置き、
//! 同期・原本は相手の証明を受け入れる前に届いたら接続を切る。
//!
//! owl とのやり取りは [`Command`] と [`Event`] で行う（IPC の 9.9.4 に対応する）。
//! 通信の様子は [`Telemetry`] として流す。型の決まった値だけで、自由な文字列・Exporter の値・証明は含まない。
//! テレメトリは揮発性で、owl が受け取りきれなければ捨てる。

use std::collections::{BTreeSet, HashMap};
use std::fmt;
use std::io;
use std::net::SocketAddr;
use std::time::Duration;

use tokio::net::UdpSocket;
use tokio::sync::mpsc;
use tokio::time::{Instant, sleep_until};

use crate::auth::{
    Action, AuthFrame, AuthHandshake, AuthStatus, MAX_PAIR_PAYLOAD, PeerId, RejectReason, Role,
};
use crate::exporter::{self, Exporter};
use crate::frame::{self, FrameReader};
use crate::gossip::{
    GOSSIP_FRAME_MAX, GossipEntry, GossipFrame, Heard, MAX_LEASE_ANNOUNCEMENT, ManifestHash, Rumors,
};
use crate::mdns;
use crate::mesh::{Existing, MeshAction, MeshPlanner};
use crate::outbox::Outbox;
use crate::retry::{self, RetryKey};
use crate::sync::{
    EVIDENCE_BYTES_PER_SEC, IdRange, LEAF_IDS, MAX_EVIDENCE_TRANSFERS, ObjectId, RateLimiter,
    SYNC_BYTES_PER_SEC, SYNC_FRAME_MAX, SyncFrame, missing, object_hash, range_digest, range_ids,
};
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
/// 同期ストリーム（双方向）。クライアントは 4、サーバーは 1。
const CLIENT_SYNC_STREAM: u64 = 4;
const SERVER_SYNC_STREAM: u64 = 1;
/// 原本のストリーム（単方向）。クライアントは 6、サーバーは 7。
const CLIENT_EVIDENCE_STREAM: u64 = 6;
const SERVER_EVIDENCE_STREAM: u64 = 7;
const SYNC_URGENCY: u8 = 2;
const EVIDENCE_URGENCY: u8 = 7;
const SYNC_OUTBOX: usize = 32 * 1024 * 1024;
/// Anti-Entropy の定期照合（9.11.3、既定 5 分）。
const ANTI_ENTROPY_INTERVAL: Duration = Duration::from_secs(300);
const MDNS_INTERVAL: Duration = Duration::from_secs(30);
/// 認証のフレームの中身の上限（種類の 1 バイト＋証明）。
const AUTH_FRAME_MAX: usize = 1 + MAX_PAIR_PAYLOAD;
/// 同時に持つ接続の上限。LAN の端末の数に十分な値。
const MAX_CONNECTIONS: usize = 64;
/// 送るデータグラムの大きさ。
const MAX_DATAGRAM: usize = 1350;
/// 新しい接続を受け付ける Initial パケットの最小の大きさ（RFC 9000 14.1。増幅攻撃を防ぐ）。
const MIN_INITIAL: usize = 1200;
/// 送信待ちの上限：認証は数フレーム分、Gossip は相手が読まずに溜まる量の上限。
const AUTH_OUTBOX: usize = 4 * 1029 + AUTH_FRAME_MAX + 4;
const GOSSIP_OUTBOX: usize = 64 * 1024;
/// owl との通り道の容量。
const CHANNEL: usize = 256;
/// 認証の失敗で接続を閉じるときのアプリケーションのエラーコード。
const CLOSE_AUTH: u64 = 1;

/// 認証用以外の既知のストリームにデータが届いたときの扱い。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StreamGate {
    /// 読んで処理する
    Read,
    /// 読まずに置く（流量制御で量は限られ、owl には渡らない）
    Hold,
    /// 接続を切る
    Refuse,
}

/// 告知は認証が済むまで読まずに置く（FR-MEM-001）。同期・原本は、相手の証明を
/// 受け入れた後に相手の判定とすれ違って届く分だけ置き、それより前は切る
/// （NFR-SEC-014）。
const fn stream_gate(gossip: bool, authenticated: bool, peer_proof_accepted: bool) -> StreamGate {
    if authenticated {
        StreamGate::Read
    } else if gossip || peer_proof_accepted {
        StreamGate::Hold
    } else {
        StreamGate::Refuse
    }
}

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
    /// 認証の後にペアリングの受け渡しを送る（9.10.3）
    PairPayload {
        /// 接続
        conn: ConnId,
        /// 受け渡す値（中身は解釈しない）
        payload: Vec<u8>,
    },
    /// 自端末の Manifest が更新された。認証済みの端末に告知する（9.11.2）
    Announce {
        /// Manifest の番号
        seq: u64,
        /// Manifest の `ObjectHash`
        hash: ManifestHash,
    },
    /// 在庫（Anti-Entropy の照合対象）
    Inventory {
        /// 要求番号
        request: u64,
        /// オブジェクト ID
        ids: Vec<ObjectId>,
    },
    /// 転送する暗号化オブジェクト
    ObjectData {
        /// 要求番号
        request: u64,
        /// オブジェクト ID
        id: ObjectId,
        /// バイト列
        bytes: Vec<u8>,
        /// 構成員の変更・鍵の更新を含む Tx か（9.11.5）
        priority: bool,
    },
    /// 求められたオブジェクトがない
    ObjectMissing {
        /// 要求番号
        request: u64,
        /// オブジェクト ID
        id: ObjectId,
    },
    /// 自端末の Manifest
    ManifestData {
        /// 要求番号
        request: u64,
        /// seq
        seq: u64,
        /// バイト列（空ならまだない）
        bytes: Vec<u8>,
    },
    /// 原本の区切り
    EvidenceData {
        /// 要求番号
        request: u64,
        /// 位置
        offset: u64,
        /// 全体
        total: u64,
        /// 包装した転送鍵
        wrapped: Vec<u8>,
        /// nonce
        nonce: Vec<u8>,
        /// 暗号文
        ciphertext: Vec<u8>,
        /// `ChunkHash`
        hash: [u8; 32],
    },
    /// 原本を渡せない
    EvidenceRefused {
        /// 要求番号
        request: u64,
        /// 理由の種類
        reason: u64,
    },
    /// 原本の取得を求める
    FetchEvidence {
        /// 相手の端末
        peer: PeerId,
        /// 証憑 ID
        evidence: ObjectId,
        /// 再開位置
        offset: u64,
    },
    /// Discovery Lease の告知を認証済みの端末へ送る（中身は解釈しない。6.21.5）
    AnnounceLease {
        /// owl が署名した告知のバイト列
        announcement: Vec<u8>,
    },
    /// 今すぐ照合する（接続番号。`None` は認証済みのすべて）
    SyncNow {
        /// 接続
        conn: Option<ConnId>,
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
    /// 認証の後にペアリングの受け渡しが届いた（9.10.3）
    PairPayload {
        /// 接続
        conn: ConnId,
        /// 受け渡された値（中身は解釈しない）
        payload: Vec<u8>,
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
    /// Discovery Lease の告知が届いた（検証は owl が行う）
    LeaseAnnounced {
        /// 接続
        conn: ConnId,
        /// 送ってきた端末
        from: PeerId,
        /// 告知のバイト列（中身は解釈しない）
        announcement: Vec<u8>,
    },
    /// 在庫がほしい
    InventoryRequest {
        /// 要求番号
        request: u64,
    },
    /// オブジェクトがほしい
    ObjectRequest {
        /// 要求番号
        request: u64,
        /// オブジェクト ID
        id: ObjectId,
    },
    /// 自端末の Manifest がほしい
    ManifestRequest {
        /// 要求番号
        request: u64,
    },
    /// 暗号化オブジェクトを受け取った
    ReceivedObject {
        /// 接続
        conn: ConnId,
        /// 送った端末
        from: PeerId,
        /// オブジェクト ID
        id: ObjectId,
        /// `ObjectHash`
        hash: [u8; 32],
        /// バイト列
        bytes: Vec<u8>,
    },
    /// Manifest を受け取った
    ReceivedManifest {
        /// 接続
        conn: ConnId,
        /// 送った端末
        from: PeerId,
        /// バイト列
        bytes: Vec<u8>,
    },
    /// 原本の区切りを求められた
    EvidenceRequest {
        /// 要求番号
        request: u64,
        /// 接続
        conn: ConnId,
        /// 要求した端末
        from: PeerId,
        /// 証憑 ID
        evidence: ObjectId,
        /// 位置
        offset: u64,
    },
    /// 原本の区切りを受け取った
    EvidenceChunk {
        /// 接続
        conn: ConnId,
        /// 送った端末
        from: PeerId,
        /// 証憑 ID
        evidence: ObjectId,
        /// 位置
        offset: u64,
        /// 全体
        total: u64,
        /// 包装した転送鍵
        wrapped: Vec<u8>,
        /// nonce
        nonce: Vec<u8>,
        /// 暗号文
        ciphertext: Vec<u8>,
        /// `ChunkHash`
        hash: [u8; 32],
    },
    /// 原本を取得できなかった
    EvidenceFailed {
        /// 相手の端末
        peer: PeerId,
        /// 証憑 ID
        evidence: ObjectId,
        /// 理由の種類
        reason: u64,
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
    start_with_discovery(local, bind, Vec::new()).await
}

/// mDNS の不透明な組織の値つきで始める。空なら発見しない。
///
/// # Errors
///
/// ソケットを開けないとき、TLS の身元・設定を作れないとき。
pub async fn start_with_discovery(
    local: PeerId,
    bind: SocketAddr,
    discovery: Vec<u8>,
) -> Result<Node, NodeError> {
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
        inventory: BTreeSet::new(),
        inventory_known: false,
        next_request: 1,
        pending_objects: HashMap::new(),
        pending_manifests: HashMap::new(),
        pending_evidence: HashMap::new(),
        discovery,
        mesh: MeshPlanner::new(),
        mdns_socket: None,
        mdns_socket_v6: None,
        last_mdns: None,
        last_anti_entropy: Instant::now(),
        sync_limiter: RateLimiter::new(SYNC_BYTES_PER_SEC),
        evidence_limiter: RateLimiter::new(EVIDENCE_BYTES_PER_SEC),
        evidence_inflight: 0,
    };
    drop(tokio::spawn(driver.run(inbox)));
    Ok(Node { addr, commands, events })
}

/// 一つの接続。
#[allow(clippy::struct_excessive_bools)]
struct Conn {
    id: ConnId,
    /// 自分が選んだ接続 ID（相手から届くパケットの宛先。待ち受けた側では Retry で渡した値）
    scid: Vec<u8>,
    quic: quiche::Connection,
    role: Role,
    /// 相手のアドレス（接続した側では相手の待ち受け、受けた側では相手の送信元）
    remote: SocketAddr,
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
    sync_reader: FrameReader,
    evidence_reader: FrameReader,
    sync_out: Outbox,
    evidence_out: Outbox,
    sync_open: bool,
    sync_started: bool,
}

impl Conn {
    fn routes(&self, dcid: &[u8]) -> bool {
        self.scid == dcid
    }

    /// 自分の告知を送るストリームと、相手の告知が届くストリーム。
    const fn sync_streams(&self) -> (u64, u64) {
        match self.role {
            Role::Client => (CLIENT_SYNC_STREAM, SERVER_SYNC_STREAM),
            Role::Server => (SERVER_SYNC_STREAM, CLIENT_SYNC_STREAM),
        }
    }

    const fn evidence_streams(&self) -> (u64, u64) {
        match self.role {
            Role::Client => (CLIENT_EVIDENCE_STREAM, SERVER_EVIDENCE_STREAM),
            Role::Server => (SERVER_EVIDENCE_STREAM, CLIENT_EVIDENCE_STREAM),
        }
    }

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
    fn drive(
        &mut self,
        out: &mut Vec<Event>,
        heard: &mut Vec<(ConnId, GossipFrame)>,
        sync: &mut Vec<(ConnId, SyncFrame)>,
    ) {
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
        if !self.pump(AUTH_STREAM, out)
            || !self.pump(self.gossip_streams().0, out)
            || !self.pump(self.sync_streams().0, out)
            || !self.pump(self.evidence_streams().0, out)
        {
            return;
        }
        let readable: Vec<u64> = self.quic.readable().collect();
        for stream in readable {
            if stream == AUTH_STREAM {
                self.read_auth(out);
            } else if stream == self.gossip_streams().1 {
                // 認証が済む前の告知は読まずに置く。owl には渡らず、量は流量制御で限られる
                // （FR-MEM-001）。認証が失敗すれば接続ごと閉じる
                if stream_gate(true, self.is_authenticated(), self.auth.peer_proof_accepted())
                    == StreamGate::Read
                    && !self.read_gossip(out, heard)
                {
                    return;
                }
            } else if stream == self.sync_streams().1 || stream == self.evidence_streams().1 {
                // 同期・原本は、相手の判定とすれ違って届く分だけ読まずに置き、
                // 相手の証明を受け入れる前に届いたものは接続を切る（NFR-SEC-014）
                match stream_gate(false, self.is_authenticated(), self.auth.peer_proof_accepted()) {
                    StreamGate::Read => {
                        if !self.read_sync(stream, out, sync) {
                            return;
                        }
                    },
                    StreamGate::Hold => {},
                    StreamGate::Refuse => {
                        out.push(Event::Telemetry(Telemetry::StreamRefused {
                            conn: self.id,
                            stream,
                        }));
                        self.abort();
                        return;
                    },
                }
            } else if self.is_authenticated() {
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
        heard: &mut Vec<(ConnId, GossipFrame)>,
    ) -> bool {
        let stream = self.gossip_streams().1;
        let mut buf = [0_u8; 4096];
        while let Ok((len, _fin)) = self.quic.stream_recv(stream, &mut buf) {
            let entries: Result<Vec<GossipFrame>, ()> = self
                .gossip_reader
                .push(buf.get(..len).unwrap_or_default())
                .map_err(drop)
                .and_then(|frames| {
                    frames
                        .iter()
                        .map(|f| GossipFrame::decode(f).map_err(drop))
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
        self.send_gossip_frame(&GossipFrame::Entry(entry.clone()), out);
    }

    fn send_gossip_frame(&mut self, frame: &GossipFrame, out: &mut Vec<Event>) {
        let stream = self.gossip_streams().0;
        let _sent = self.send_framed(stream, &frame.encode(), GOSSIP_FRAME_MAX, out);
    }

    fn read_sync(
        &mut self,
        stream: u64,
        out: &mut Vec<Event>,
        sync: &mut Vec<(ConnId, SyncFrame)>,
    ) -> bool {
        let mut buf = vec![0_u8; 65536];
        while let Ok((len, _fin)) = self.quic.stream_recv(stream, &mut buf) {
            let reader = if stream == self.sync_streams().1 {
                &mut self.sync_reader
            } else {
                &mut self.evidence_reader
            };
            let frames = reader.push(buf.get(..len).unwrap_or_default());
            let decoded: Result<Vec<SyncFrame>, ()> = frames.map_err(drop).and_then(|frames| {
                frames
                    .iter()
                    .map(|f| SyncFrame::decode(f).ok_or(()))
                    .collect()
            });
            let Ok(decoded) = decoded else {
                out.push(Event::Telemetry(Telemetry::StreamRefused { conn: self.id, stream }));
                self.abort();
                return false;
            };
            sync.extend(decoded.into_iter().map(|f| (self.id, f)));
        }
        true
    }

    fn send_sync(&mut self, frame: &SyncFrame, out: &mut Vec<Event>) {
        let stream = self.sync_streams().0;
        let _sent = self.send_framed(stream, &frame.encode(), SYNC_FRAME_MAX, out);
    }

    /// 構成員の変更・鍵の更新を含む Tx は送信待ちの先頭側に入れる（9.11.5）。
    fn send_sync_priority(&mut self, frame: &SyncFrame, out: &mut Vec<Event>) {
        let stream = self.sync_streams().0;
        let queued = frame::encode(&frame.encode(), SYNC_FRAME_MAX)
            .is_ok_and(|framed| self.outbox(stream).push_priority(&framed).is_ok());
        if !queued {
            out.push(Event::Telemetry(Telemetry::StreamBlocked { conn: self.id, stream }));
            self.abort();
            return;
        }
        let _sent = self.pump(stream, out);
    }

    fn send_evidence(&mut self, frame: &SyncFrame, out: &mut Vec<Event>) {
        let stream = self.evidence_streams().0;
        let _sent = self.send_framed(stream, &frame.encode(), SYNC_FRAME_MAX, out);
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
        let sync_stream = self.sync_streams().0;
        let evidence_stream = self.evidence_streams().0;
        let Self {
            quic,
            auth_out,
            gossip_out,
            sync_out,
            evidence_out,
            ..
        } = self;
        let outbox = if stream == AUTH_STREAM {
            auth_out
        } else if stream == sync_stream {
            sync_out
        } else if stream == evidence_stream {
            evidence_out
        } else {
            gossip_out
        };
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
        } else if stream == self.sync_streams().0 {
            &mut self.sync_out
        } else if stream == self.evidence_streams().0 {
            &mut self.evidence_out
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
                Action::PairPayload(payload) => {
                    out.push(Event::PairPayload { conn: self.id, payload });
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
    inventory: BTreeSet<ObjectId>,
    inventory_known: bool,
    next_request: u64,
    pending_objects: HashMap<u64, (ConnId, ObjectId)>,
    pending_manifests: HashMap<u64, ConnId>,
    pending_evidence: HashMap<u64, (ConnId, ObjectId)>,
    discovery: Vec<u8>,
    /// Full Mesh の接続計画（T12-01）
    mesh: MeshPlanner,
    mdns_socket: Option<UdpSocket>,
    mdns_socket_v6: Option<UdpSocket>,
    last_mdns: Option<Instant>,
    last_anti_entropy: Instant,
    sync_limiter: RateLimiter,
    evidence_limiter: RateLimiter,
    evidence_inflight: usize,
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
                .unwrap_or(Duration::from_secs(1))
                .min(Duration::from_secs(1));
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
            let mut sync = Vec::new();
            for conn in &mut self.conns {
                conn.drive(&mut self.pending, &mut heard, &mut sync);
            }
            self.gossip(heard);
            self.sync_frames(sync);
            self.periodic().await;
            self.flush().await;
            for gone in self.conns.extract_if(.., |c| c.quic.is_closed()) {
                // 自分から張った接続の成否を計画に返し、失敗した相手への再接続を間引く。
                if gone.role == Role::Client {
                    if gone.is_authenticated() {
                        self.mesh.succeeded(gone.remote);
                    } else {
                        self.mesh
                            .failed(gone.remote, self.epoch.elapsed());
                    }
                }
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
    fn gossip(&mut self, heard: Vec<(ConnId, GossipFrame)>) {
        let known = self.rumors.known();
        for conn in &mut self.conns {
            if conn.is_authenticated() && !conn.sync_open {
                conn.sync_open = true;
                let sync_stream = conn.sync_streams().0;
                let evidence_stream = conn.evidence_streams().0;
                let _ignored = conn
                    .quic
                    .stream_priority(sync_stream, SYNC_URGENCY, false);
                let _ignored = conn
                    .quic
                    .stream_priority(evidence_stream, EVIDENCE_URGENCY, true);
            }
            if conn.is_authenticated() && !conn.gossip_open {
                conn.gossip_open = true;
                let own = conn.gossip_streams().0;
                let _ignored = conn
                    .quic
                    .stream_priority(own, GOSSIP_URGENCY, true);
                for entry in &known {
                    conn.send_gossip(entry, &mut self.pending);
                }
                for announcement in self.rumors.known_leases() {
                    conn.send_gossip_frame(&GossipFrame::Lease(announcement), &mut self.pending);
                }
            }
        }
        for (from, frame) in heard {
            let Some(sender) = self
                .conns
                .iter()
                .find(|c| c.id == from && c.is_authenticated())
                .and_then(|c| c.peer)
            else {
                continue;
            };
            let entry = match frame {
                GossipFrame::Entry(entry) => entry,
                GossipFrame::Lease(announcement) => {
                    if self.rumors.hear_lease(announcement.clone()) {
                        self.conns
                            .iter_mut()
                            .filter(|c| c.id != from && c.gossip_open)
                            .for_each(|c| {
                                c.send_gossip_frame(
                                    &GossipFrame::Lease(announcement.clone()),
                                    &mut self.pending,
                                );
                            });
                        self.pending.push(Event::LeaseAnnounced {
                            conn: from,
                            from: sender,
                            announcement,
                        });
                    }
                    continue;
                },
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

    const fn request(&mut self) -> u64 {
        let request = self.next_request;
        self.next_request += 1;
        request
    }

    fn start_sync(&mut self, conn_id: ConnId) {
        if !self.inventory_known {
            let request = self.request();
            self.pending
                .push(Event::InventoryRequest { request });
            return;
        }
        if let Some(conn) = self
            .conns
            .iter_mut()
            .find(|c| c.id == conn_id && c.is_authenticated())
        {
            conn.sync_started = true;
            conn.send_sync(&SyncFrame::ManifestQuery, &mut self.pending);
            conn.send_sync(&SyncFrame::RangeQuery { range: IdRange::all() }, &mut self.pending);
        }
    }

    #[allow(clippy::too_many_lines)]
    fn sync_frames(&mut self, frames: Vec<(ConnId, SyncFrame)>) {
        for (conn_id, frame) in frames {
            let Some(peer) = self
                .conns
                .iter()
                .find(|c| c.id == conn_id && c.is_authenticated())
                .and_then(|c| c.peer)
            else {
                continue;
            };
            match frame {
                SyncFrame::RangeQuery { range } => {
                    let (count, hash) = range_digest(&self.inventory, range);
                    let ids = if count <= u64::try_from(LEAF_IDS).unwrap_or(u64::MAX) {
                        range_ids(&self.inventory, range)
                    } else {
                        Vec::new()
                    };
                    if let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                        conn.send_sync(
                            &SyncFrame::RangeReply { range, count, hash, ids },
                            &mut self.pending,
                        );
                    }
                },
                SyncFrame::RangeReply { range, count, hash, ids } => {
                    let (local_count, local_hash) = range_digest(&self.inventory, range);
                    if count == local_count && hash == local_hash {
                        continue;
                    }
                    if !ids.is_empty() || count <= u64::try_from(LEAF_IDS).unwrap_or(u64::MAX) {
                        let want = missing(&self.inventory, &ids);
                        if !want.is_empty()
                            && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                        {
                            conn.send_sync(&SyncFrame::Want { ids: want }, &mut self.pending);
                        }
                    } else if let Some((left, right)) = range.split()
                        && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                    {
                        conn.send_sync(&SyncFrame::RangeQuery { range: left }, &mut self.pending);
                        conn.send_sync(&SyncFrame::RangeQuery { range: right }, &mut self.pending);
                    }
                },
                SyncFrame::Want { ids } => {
                    for id in ids.into_iter().take(1024) {
                        let request = self.request();
                        let _ignored = self
                            .pending_objects
                            .insert(request, (conn_id, id));
                        self.pending
                            .push(Event::ObjectRequest { request, id });
                    }
                },
                SyncFrame::Object { id, hash, bytes } => {
                    let _ignored = self.inventory.insert(id);
                    self.pending.push(Event::ReceivedObject {
                        conn: conn_id,
                        from: peer,
                        id,
                        hash,
                        bytes,
                    });
                },
                SyncFrame::ObjectMissing { .. } => {},
                SyncFrame::ManifestQuery => {
                    let request = self.request();
                    let _ignored = self.pending_manifests.insert(request, conn_id);
                    self.pending
                        .push(Event::ManifestRequest { request });
                },
                SyncFrame::Manifest { bytes, .. } => {
                    if !bytes.is_empty() {
                        self.pending.push(Event::ReceivedManifest {
                            conn: conn_id,
                            from: peer,
                            bytes,
                        });
                    }
                },
                SyncFrame::EvidenceQuery { evidence, offset } => {
                    if self.evidence_inflight >= MAX_EVIDENCE_TRANSFERS {
                        if let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                            conn.send_sync(
                                &SyncFrame::EvidenceRefused { evidence, reason: 6 },
                                &mut self.pending,
                            );
                        }
                        continue;
                    }
                    self.evidence_inflight += 1;
                    let request = self.request();
                    let _ignored = self
                        .pending_evidence
                        .insert(request, (conn_id, evidence));
                    self.pending.push(Event::EvidenceRequest {
                        request,
                        conn: conn_id,
                        from: peer,
                        evidence,
                        offset,
                    });
                },
                SyncFrame::EvidenceChunk {
                    evidence,
                    offset,
                    total,
                    wrapped,
                    nonce,
                    ciphertext,
                    hash,
                } => {
                    let plain_len =
                        u64::try_from(ciphertext.len().saturating_sub(16)).unwrap_or(u64::MAX);
                    self.pending.push(Event::EvidenceChunk {
                        conn: conn_id,
                        from: peer,
                        evidence,
                        offset,
                        total,
                        wrapped,
                        nonce,
                        ciphertext,
                        hash,
                    });
                    let next = offset + plain_len;
                    if next < total
                        && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                    {
                        conn.send_sync(
                            &SyncFrame::EvidenceQuery { evidence, offset: next },
                            &mut self.pending,
                        );
                    }
                },
                SyncFrame::EvidenceRefused { evidence, reason } => {
                    self.pending
                        .push(Event::EvidenceFailed { peer, evidence, reason });
                },
            }
        }
    }

    async fn periodic(&mut self) {
        let now = Instant::now();
        // 認証済みで未開始の接続の照合を始める
        let unstarted: Vec<ConnId> = self
            .conns
            .iter()
            .filter(|c| c.is_authenticated() && !c.sync_started)
            .map(|c| c.id)
            .collect();
        for conn_id in unstarted {
            self.start_sync(conn_id);
        }
        if now.duration_since(self.last_anti_entropy) >= ANTI_ENTROPY_INTERVAL {
            self.last_anti_entropy = now;
            self.inventory_known = false;
            let conns: Vec<ConnId> = self
                .conns
                .iter()
                .filter(|c| c.is_authenticated())
                .map(|c| c.id)
                .collect();
            for conn_id in conns {
                if let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                    conn.sync_started = false;
                }
                self.start_sync(conn_id);
            }
        }
        self.mdns(now).await;
        self.apply_mesh_plan();
    }

    /// Full Mesh の接続計画を適用する（T12-01）：発見した相手へ接続し、重複を閉じる。
    fn apply_mesh_plan(&mut self) {
        let existing: Vec<Existing> = self
            .conns
            .iter()
            .filter(|c| !c.quic.is_closed())
            .map(|c| Existing {
                conn: c.id.0,
                addr: c.remote,
                role: c.role,
                peer: c.peer,
                authenticated: c.is_authenticated(),
            })
            .collect();
        let actions =
            self.mesh
                .plan(self.addr, self.local, &existing, MAX_CONNECTIONS, self.epoch.elapsed());
        for action in actions {
            match action {
                MeshAction::Dial(to) => self.command(Command::Connect(to)),
                MeshAction::Close(conn) => {
                    if let Some(c) = self
                        .conns
                        .iter_mut()
                        .find(|c| c.id == ConnId(conn))
                    {
                        c.abort();
                    }
                },
            }
        }
    }

    async fn mdns(&mut self, now: Instant) {
        if self.discovery.is_empty() {
            return;
        }
        if self.mdns_socket.is_none() {
            let socket =
                UdpSocket::bind((std::net::Ipv4Addr::UNSPECIFIED, mdns::MULTICAST.1)).await;
            if let Ok(socket) = socket {
                let _ignored =
                    socket.join_multicast_v4(mdns::MULTICAST.0, std::net::Ipv4Addr::UNSPECIFIED);
                self.mdns_socket = Some(socket);
            } else {
                return;
            }
        }
        if self.mdns_socket_v6.is_none()
            && let Ok(socket) =
                UdpSocket::bind((std::net::Ipv6Addr::UNSPECIFIED, mdns::MULTICAST_V6.1)).await
        {
            let _ignored = socket.join_multicast_v6(&mdns::MULTICAST_V6.0, 0);
            self.mdns_socket_v6 = Some(socket);
        }
        let due = self
            .last_mdns
            .is_none_or(|last| now.duration_since(last) >= MDNS_INTERVAL);
        if due {
            self.last_mdns = Some(now);
            if let Some(socket) = &self.mdns_socket {
                let instance = hex_bytes(self.discovery.get(..8).unwrap_or_default());
                let packet = mdns::advertisement(&instance, &self.discovery, self.addr);
                let _ignored = socket.send_to(&packet, mdns::MULTICAST).await;
                let _ignored = socket
                    .send_to(&mdns::query(), mdns::MULTICAST)
                    .await;
            }
            if let Some(socket) = &self.mdns_socket_v6 {
                let instance = hex_bytes(self.discovery.get(..8).unwrap_or_default());
                let packet = mdns::advertisement(&instance, &self.discovery, self.addr);
                let _ignored = socket.send_to(&packet, mdns::MULTICAST_V6).await;
                let _ignored = socket
                    .send_to(&mdns::query(), mdns::MULTICAST_V6)
                    .await;
            }
        }
        // 届いた広告を読み、同じ組織の端末に接続する（認証までは同期しない）
        let mut buf = [0_u8; 2048];
        let mut found_addrs = Vec::new();
        if let Some(socket) = &self.mdns_socket {
            while let Ok((len, _from)) =
                tokio::time::timeout(Duration::from_millis(1), socket.recv_from(&mut buf))
                    .await
                    .unwrap_or_else(|_| Err(io::Error::from(io::ErrorKind::WouldBlock)))
            {
                if let Some(found) = mdns::parse_advertisement(buf.get(..len).unwrap_or_default()) {
                    let ours = hex_bytes(&self.discovery);
                    if found.org == ours && found.addr != self.addr {
                        found_addrs.push(found.addr);
                    }
                }
            }
        }
        if let Some(socket) = &self.mdns_socket_v6 {
            while let Ok((len, _from)) =
                tokio::time::timeout(Duration::from_millis(1), socket.recv_from(&mut buf))
                    .await
                    .unwrap_or_else(|_| Err(io::Error::from(io::ErrorKind::WouldBlock)))
            {
                if let Some(found) = mdns::parse_advertisement(buf.get(..len).unwrap_or_default()) {
                    let ours = hex_bytes(&self.discovery);
                    if found.org == ours && found.addr != self.addr {
                        found_addrs.push(found.addr);
                    }
                }
            }
        }
        for addr in found_addrs {
            self.mesh.observe(addr, self.epoch.elapsed());
        }
        self.apply_mesh_plan();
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
        let id = self.add(scid, quic, Role::Server, from);
        self.telemetry(Telemetry::Incoming { conn: id, from });
        Some(self.conns.len().saturating_sub(1))
    }

    #[allow(clippy::too_many_lines)]
    fn command(&mut self, command: Command) {
        match command {
            Command::Connect(to) => {
                // 既に同じ相手へ接続中なら重ねて張らない（Full Mesh の重複防止。T12-01）。
                // ペアリング・原本取得の明示的な接続も、既存の接続があればそれで足りる。
                if self
                    .conns
                    .iter()
                    .any(|c| c.role == Role::Client && c.remote == to && !c.quic.is_closed())
                {
                    return;
                }
                self.mesh.observe(to, self.epoch.elapsed());
                self.mesh.attempted(to, self.epoch.elapsed());
                let quic = (self.conns.len() < MAX_CONNECTIONS)
                    .then(fresh_scid)
                    .flatten()
                    .and_then(|scid| {
                        let id = quiche::ConnectionId::from_ref(&scid);
                        quiche::connect(None, &id, self.addr, to, &mut self.client)
                            .ok()
                            .map(|quic| (scid, quic))
                    });
                if let Some((scid, quic)) = quic {
                    let id = self.add(scid, quic, Role::Client, to);
                    self.telemetry(Telemetry::Dialing { conn: id, to });
                } else {
                    self.mesh.failed(to, self.epoch.elapsed());
                    self.telemetry(Telemetry::DialFailed { to });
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
            Command::PairPayload { conn, payload } => {
                if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn) {
                    let actions = c.auth.on_local_pair(payload);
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
            Command::Inventory { ids, .. } => {
                self.inventory = ids.into_iter().collect();
                self.inventory_known = true;
                let conns: Vec<ConnId> = self
                    .conns
                    .iter()
                    .filter(|c| c.is_authenticated() && !c.sync_started)
                    .map(|c| c.id)
                    .collect();
                for conn_id in conns {
                    self.start_sync(conn_id);
                }
            },
            Command::ObjectData { request, id, bytes, priority } => {
                if let Some((conn_id, wanted)) = self.pending_objects.remove(&request)
                    && wanted == id
                    && self
                        .sync_limiter
                        .allow(self.epoch.elapsed(), u64::try_from(bytes.len()).unwrap_or(u64::MAX))
                    && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                {
                    let frame = SyncFrame::Object { id, hash: object_hash(&bytes), bytes };
                    if priority {
                        conn.send_sync_priority(&frame, &mut self.pending);
                    } else {
                        conn.send_sync(&frame, &mut self.pending);
                    }
                }
            },
            Command::ObjectMissing { request, id } => {
                if let Some((conn_id, _)) = self.pending_objects.remove(&request)
                    && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                {
                    conn.send_sync(&SyncFrame::ObjectMissing { id }, &mut self.pending);
                }
            },
            Command::ManifestData { request, seq, bytes } => {
                if let Some(conn_id) = self.pending_manifests.remove(&request)
                    && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                {
                    conn.send_sync(&SyncFrame::Manifest { seq, bytes }, &mut self.pending);
                }
            },
            Command::EvidenceData {
                request,
                offset,
                total,
                wrapped,
                nonce,
                ciphertext,
                hash,
            } => {
                self.evidence_inflight = self.evidence_inflight.saturating_sub(1);
                if let Some((conn_id, evidence)) = self.pending_evidence.remove(&request)
                    && self.evidence_limiter.allow(
                        self.epoch.elapsed(),
                        u64::try_from(ciphertext.len()).unwrap_or(u64::MAX),
                    )
                    && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                {
                    conn.send_evidence(
                        &SyncFrame::EvidenceChunk {
                            evidence,
                            offset,
                            total,
                            wrapped,
                            nonce,
                            ciphertext,
                            hash,
                        },
                        &mut self.pending,
                    );
                }
            },
            Command::EvidenceRefused { request, reason } => {
                self.evidence_inflight = self.evidence_inflight.saturating_sub(1);
                if let Some((conn_id, evidence)) = self.pending_evidence.remove(&request)
                    && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                {
                    conn.send_sync(
                        &SyncFrame::EvidenceRefused { evidence, reason },
                        &mut self.pending,
                    );
                }
            },
            Command::FetchEvidence { peer, evidence, offset } => {
                let target = self
                    .conns
                    .iter()
                    .find(|c| c.is_authenticated() && c.peer == Some(peer))
                    .map(|c| c.id);
                match target {
                    Some(conn_id) => {
                        if let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                            conn.send_sync(
                                &SyncFrame::EvidenceQuery { evidence, offset },
                                &mut self.pending,
                            );
                        }
                    },
                    None => self
                        .pending
                        .push(Event::EvidenceFailed { peer, evidence, reason: 7 }),
                }
            },
            Command::AnnounceLease { announcement } => {
                if !announcement.is_empty() && announcement.len() <= MAX_LEASE_ANNOUNCEMENT {
                    self.rumors.announce_lease(announcement.clone());
                    for conn in self.conns.iter_mut().filter(|c| c.gossip_open) {
                        conn.send_gossip_frame(
                            &GossipFrame::Lease(announcement.clone()),
                            &mut self.pending,
                        );
                    }
                }
            },
            Command::SyncNow { conn } => {
                self.inventory_known = false;
                let conns: Vec<ConnId> = self
                    .conns
                    .iter()
                    .filter(|c| c.is_authenticated() && conn.is_none_or(|wanted| wanted == c.id))
                    .map(|c| c.id)
                    .collect();
                for conn_id in conns {
                    if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                        c.sync_started = false;
                    }
                    self.start_sync(conn_id);
                }
            },
        }
    }

    fn add(
        &mut self,
        scid: Vec<u8>,
        quic: quiche::Connection,
        role: Role,
        remote: SocketAddr,
    ) -> ConnId {
        let id = ConnId(self.next);
        self.next += 1;
        self.conns.push(Conn {
            id,
            scid,
            quic,
            role,
            remote,
            auth: AuthHandshake::new(role, self.local),
            reader: FrameReader::new(AUTH_FRAME_MAX),
            started: false,
            peer: None,
            gossip_reader: FrameReader::new(GOSSIP_FRAME_MAX),
            gossip_open: false,
            auth_out: Outbox::new(AUTH_OUTBOX),
            gossip_out: Outbox::new(GOSSIP_OUTBOX),
            sync_reader: FrameReader::new(SYNC_FRAME_MAX),
            evidence_reader: FrameReader::new(SYNC_FRAME_MAX),
            sync_out: Outbox::new(SYNC_OUTBOX),
            evidence_out: Outbox::new(SYNC_OUTBOX),
            sync_open: false,
            sync_started: false,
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
            // ペーシング（9.11.5）：quiche の示す送信時刻まで待ってから送る
            while let Ok((len, info)) = conn.quic.send(&mut packet) {
                if let Some(wait) = info
                    .at
                    .checked_duration_since(std::time::Instant::now())
                {
                    tokio::time::sleep(wait).await;
                }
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

fn hex_bytes(bytes: &[u8]) -> String {
    use std::fmt::Write as _;
    bytes.iter().fold(String::new(), |mut acc, b| {
        let _ignored = write!(acc, "{b:02x}");
        acc
    })
}

#[cfg(test)]
mod tests {
    use super::{StreamGate, stream_gate};

    #[test]
    fn fr_mem_001_gossip_before_authentication_is_held_unread() {
        assert_eq!(stream_gate(true, false, false), StreamGate::Hold);
        assert_eq!(stream_gate(true, false, true), StreamGate::Hold);
        assert_eq!(stream_gate(true, true, true), StreamGate::Read);
    }

    #[test]
    fn nfr_sec_014_sync_and_evidence_before_peer_proof_are_refused() {
        assert_eq!(stream_gate(false, false, false), StreamGate::Refuse);
        assert_eq!(stream_gate(false, false, true), StreamGate::Hold);
        assert_eq!(stream_gate(false, true, true), StreamGate::Read);
    }
}
