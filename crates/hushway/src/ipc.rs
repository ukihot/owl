//! owl との IPC（設計書 9.9.3・9.9.4、`proto/owl/ipc/v1/ipc.proto`）。
//!
//! 4 バイト（ビッグエンディアン）の長さを前置した Protocol Buffers のメッセージを交わす。
//! hushway は接続するとまず [`Hello`](wire::Hello)（版とセッショントークン）を送り、owl の
//! `Start` を受けてから待ち受けを始める。owl からの値はすべて信頼できない入力として、長さ・型・
//! 識別子を確かめてから使う（NFR-SEC-014）。秘密の値を含む符号化の領域は、送った後に消す。

pub mod wire;

use std::fmt;
use std::io;
use std::net::{IpAddr, SocketAddr};

use tokio::io::{AsyncRead, AsyncReadExt, AsyncWrite, AsyncWriteExt};
use tokio::sync::mpsc;
use zeroize::Zeroize;

use crate::auth::{MAX_PAIR_PAYLOAD, MAX_PROOF, PeerId, RejectReason, Role};
use crate::discovery::{HashMode, ScanError, ScanLimits, ScanReport};
use crate::gossip::{MAX_LEASE_ANNOUNCEMENT, ManifestHash};
use crate::node::{self, Command, ConnId, Event, NodeError, Telemetry};
use crate::sync::ObjectId;

/// プロトコルの版。
pub const VERSION: u32 = 1;
/// メッセージの最大長（バイト）。
pub const MAX_MESSAGE: usize = 16 * 1024 * 1024;
/// セッショントークンの長さ（バイト）。
pub const TOKEN_LEN: usize = 32;

/// owl が起動のたびに作り、標準入力で渡す一回限りの値。手放すときに消す。
pub struct SessionToken([u8; TOKEN_LEN]);

impl SessionToken {
    /// 16 進の文字列（64 文字）から読む。
    #[must_use]
    pub fn from_hex(hex: &str) -> Option<Self> {
        let digits = hex.as_bytes();
        if digits.len() != 2 * TOKEN_LEN {
            return None;
        }
        let mut token = Self([0; TOKEN_LEN]);
        let (pairs, _rest) = digits.as_chunks::<2>();
        for (byte, &[high, low]) in token.0.iter_mut().zip(pairs) {
            *byte = nibble(high)? << 4 | nibble(low)?;
        }
        Some(token)
    }
}

fn nibble(digit: u8) -> Option<u8> {
    char::from(digit)
        .to_digit(16)
        .and_then(|d| u8::try_from(d).ok())
}

impl Drop for SessionToken {
    fn drop(&mut self) {
        self.0.zeroize();
    }
}

impl fmt::Debug for SessionToken {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("SessionToken(..)")
    }
}

/// owl からの指示（確かめた後の値）。
#[derive(Debug, PartialEq, Eq)]
pub enum Request {
    /// 待ち受けを始める（最初に一度だけ）
    Start {
        /// 自端末の Peer ID
        peer: PeerId,
        /// 待ち受けるアドレス
        listen: SocketAddr,
        /// mDNS の不透明な組織の値（空なら発見しない）
        discovery: Vec<u8>,
    },
    /// 駆動部への指示
    Command(NodeCommand),
    /// 保存先のファイル探索（駆動部ではなく走査のスレッドで実行する。6.21.5）
    Scan {
        /// 要求番号
        request: u64,
        /// 保存先のフォルダ
        root: std::path::PathBuf,
        /// 上限
        limits: ScanLimits,
        /// ハッシュの読み方
        mode: HashMode,
    },
}

/// 駆動部への指示（[`Command`] の比較できる写し）。
#[derive(Debug, PartialEq, Eq)]
pub enum NodeCommand {
    /// 相手に接続する
    Connect(SocketAddr),
    /// owl が作った証明
    AuthProof {
        /// 接続
        conn: ConnId,
        /// 証明
        proof: Vec<u8>,
    },
    /// 証明できないので断る
    Decline {
        /// 接続
        conn: ConnId,
    },
    /// 相手の証明に対する判定
    PeerVerdict {
        /// 接続
        conn: ConnId,
        /// 受け入れるか
        accepted: bool,
    },
    /// 認証の後にペアリングの受け渡しを送る
    PairPayload {
        /// 接続
        conn: ConnId,
        /// 受け渡す値
        payload: Vec<u8>,
    },
    /// 自端末の Manifest の告知
    Announce {
        /// Manifest の番号
        seq: u64,
        /// Manifest の `ObjectHash`
        hash: ManifestHash,
    },
    /// 在庫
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
        /// バイト列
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
    /// 今すぐ照合する
    SyncNow {
        /// 接続（None はすべて）
        conn: Option<ConnId>,
    },
    /// Discovery Lease の告知（中身は解釈しない。6.21.5）
    AnnounceLease {
        /// owl が署名した告知のバイト列
        announcement: Vec<u8>,
    },
}

impl From<NodeCommand> for Command {
    fn from(command: NodeCommand) -> Self {
        match command {
            NodeCommand::Connect(to) => Self::Connect(to),
            NodeCommand::AuthProof { conn, proof } => Self::AuthProof { conn, proof },
            NodeCommand::Decline { conn } => Self::Decline { conn },
            NodeCommand::PeerVerdict { conn, accepted } => Self::PeerVerdict { conn, accepted },
            NodeCommand::PairPayload { conn, payload } => Self::PairPayload { conn, payload },
            NodeCommand::Announce { seq, hash } => Self::Announce { seq, hash },
            NodeCommand::Inventory { request, ids } => Self::Inventory { request, ids },
            NodeCommand::ObjectData { request, id, bytes, priority } => {
                Self::ObjectData { request, id, bytes, priority }
            },
            NodeCommand::ObjectMissing { request, id } => Self::ObjectMissing { request, id },
            NodeCommand::ManifestData { request, seq, bytes } => {
                Self::ManifestData { request, seq, bytes }
            },
            NodeCommand::EvidenceData {
                request,
                offset,
                total,
                wrapped,
                nonce,
                ciphertext,
                hash,
            } => Self::EvidenceData {
                request,
                offset,
                total,
                wrapped,
                nonce,
                ciphertext,
                hash,
            },
            NodeCommand::EvidenceRefused { request, reason } => {
                Self::EvidenceRefused { request, reason }
            },
            NodeCommand::FetchEvidence { peer, evidence, offset } => {
                Self::FetchEvidence { peer, evidence, offset }
            },
            NodeCommand::SyncNow { conn } => Self::SyncNow { conn },
            NodeCommand::AnnounceLease { announcement } => Self::AnnounceLease { announcement },
        }
    }
}

/// IPC の失敗。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IpcError {
    /// 読み書きに失敗した
    Io(io::ErrorKind),
    /// 最大長を超えるメッセージ
    TooLarge,
    /// 符号化・長さ・識別子・値が定義に合わない
    Malformed,
    /// 順序に合わないメッセージ（`Start` の前の指示、2 度目の `Start`）
    OutOfOrder,
    /// 待ち受けを始められなかった
    StartFailed(wire::Failure),
}

impl fmt::Display for IpcError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(kind) => write!(f, "ipc i/o: {kind}"),
            Self::TooLarge => f.write_str("ipc message too large"),
            Self::Malformed => f.write_str("malformed ipc message"),
            Self::OutOfOrder => f.write_str("ipc message out of order"),
            Self::StartFailed(failure) => write!(f, "could not start: {failure:?}"),
        }
    }
}

impl std::error::Error for IpcError {}

impl From<io::Error> for IpcError {
    fn from(e: io::Error) -> Self {
        Self::Io(e.kind())
    }
}

/// 走査の要求を読み、確かめる（フォルダの形と上限の範囲）。
fn decode_scan(scan: wire::ScanStorage) -> Result<Request, IpcError> {
    if scan.root.is_empty() || scan.root.len() > 4096 || scan.root.contains('\0') {
        return Err(IpcError::Malformed);
    }
    Ok(Request::Scan {
        request: scan.request,
        root: std::path::PathBuf::from(scan.root),
        limits: ScanLimits {
            max_entries: usize::try_from(scan.max_entries).map_err(|_| IpcError::Malformed)?,
            max_depth: usize::try_from(scan.max_depth).map_err(|_| IpcError::Malformed)?,
            max_file_bytes: scan.max_file_bytes,
        },
        mode: if scan.full_hash {
            HashMode::Full
        } else {
            HashMode::Partial
        },
    })
}

/// owl からのメッセージを読み、確かめる。
///
/// # Errors
///
/// 符号化・長さ・識別子・値が定義に合わないとき。
pub fn decode_request(bytes: &[u8]) -> Result<Request, IpcError> {
    use wire::to_engine::Body;
    let message =
        <wire::ToEngine as prost::Message>::decode(bytes).map_err(|_| IpcError::Malformed)?;
    let command = match message.body.ok_or(IpcError::Malformed)? {
        Body::Start(start) => {
            if !(start.discovery.is_empty() || start.discovery.len() == 32) {
                return Err(IpcError::Malformed);
            }
            return Ok(Request::Start {
                peer: peer_id(&start.peer_id)?,
                listen: socket_addr(start.listen.as_ref())?,
                discovery: start.discovery,
            });
        },
        Body::Connect(connect) => NodeCommand::Connect(socket_addr(connect.to.as_ref())?),
        Body::AuthProof(proof) if proof.proof.len() <= MAX_PROOF => NodeCommand::AuthProof {
            conn: ConnId(proof.conn),
            proof: proof.proof,
        },
        Body::AuthDecline(decline) => NodeCommand::Decline { conn: ConnId(decline.conn) },
        Body::PeerVerdict(verdict) => NodeCommand::PeerVerdict {
            conn: ConnId(verdict.conn),
            accepted: verdict.accepted,
        },
        Body::PairPayload(pair) if pair.payload.len() <= MAX_PAIR_PAYLOAD => {
            NodeCommand::PairPayload {
                conn: ConnId(pair.conn),
                payload: pair.payload,
            }
        },
        Body::Announce(announce) => NodeCommand::Announce {
            seq: announce.seq,
            hash: ManifestHash::new(announce.hash).ok_or(IpcError::Malformed)?,
        },
        Body::Inventory(inventory) if inventory.ids.len() % 16 == 0 => NodeCommand::Inventory {
            request: inventory.request,
            ids: inventory.ids.as_chunks::<16>().0.to_vec(),
        },
        Body::ObjectData(object) => NodeCommand::ObjectData {
            request: object.request,
            id: object_id(&object.id)?,
            bytes: object.body,
            priority: object.priority,
        },
        Body::ObjectMissing(missing) => NodeCommand::ObjectMissing {
            request: missing.request,
            id: object_id(&missing.id)?,
        },
        Body::ManifestData(manifest) => NodeCommand::ManifestData {
            request: manifest.request,
            seq: manifest.seq,
            bytes: manifest.body,
        },
        Body::EvidenceData(evidence)
            if evidence.wrapped.len() <= 4096 && evidence.nonce.len() <= 64 =>
        {
            NodeCommand::EvidenceData {
                request: evidence.request,
                offset: evidence.offset,
                total: evidence.total,
                wrapped: evidence.wrapped,
                nonce: evidence.nonce,
                ciphertext: evidence.ciphertext,
                hash: hash32(&evidence.hash)?,
            }
        },
        Body::EvidenceRefused(refused) => NodeCommand::EvidenceRefused {
            request: refused.request,
            reason: refused.reason,
        },
        Body::FetchEvidence(fetch) => NodeCommand::FetchEvidence {
            peer: peer_id(&fetch.peer)?,
            evidence: object_id(&fetch.evidence)?,
            offset: fetch.offset,
        },
        Body::SyncNow(sync) => NodeCommand::SyncNow {
            conn: (sync.conn != 0).then_some(ConnId(sync.conn)),
        },
        Body::LeaseAnnounce(lease)
            if !lease.announcement.is_empty()
                && lease.announcement.len() <= MAX_LEASE_ANNOUNCEMENT =>
        {
            NodeCommand::AnnounceLease { announcement: lease.announcement }
        },
        Body::ScanStorage(scan) => return decode_scan(scan),
        Body::AuthProof(_)
        | Body::PairPayload(_)
        | Body::Inventory(_)
        | Body::EvidenceData(_)
        | Body::LeaseAnnounce(_) => {
            return Err(IpcError::Malformed);
        },
    };
    Ok(Request::Command(command))
}

fn object_id(bytes: &[u8]) -> Result<ObjectId, IpcError> {
    <[u8; 16]>::try_from(bytes).map_err(|_| IpcError::Malformed)
}

fn hash32(bytes: &[u8]) -> Result<[u8; 32], IpcError> {
    <[u8; 32]>::try_from(bytes).map_err(|_| IpcError::Malformed)
}

fn peer_id(bytes: &[u8]) -> Result<PeerId, IpcError> {
    <[u8; 16]>::try_from(bytes)
        .map(PeerId)
        .map_err(|_| IpcError::Malformed)
}

fn socket_addr(address: Option<&wire::SocketAddress>) -> Result<SocketAddr, IpcError> {
    let address = address.ok_or(IpcError::Malformed)?;
    let ip = match address.ip.len() {
        4 => <[u8; 4]>::try_from(&address.ip[..]).map(IpAddr::from),
        16 => <[u8; 16]>::try_from(&address.ip[..]).map(IpAddr::from),
        _ => return Err(IpcError::Malformed),
    }
    .map_err(|_| IpcError::Malformed)?;
    let port = u16::try_from(address.port).map_err(|_| IpcError::Malformed)?;
    Ok(SocketAddr::new(ip, port))
}

fn wire_address(addr: SocketAddr) -> wire::SocketAddress {
    let ip = match addr.ip() {
        IpAddr::V4(v4) => v4.octets().to_vec(),
        IpAddr::V6(v6) => v6.octets().to_vec(),
    };
    wire::SocketAddress { ip, port: u32::from(addr.port()) }
}

const fn wire_role(role: Role) -> wire::Role {
    match role {
        Role::Client => wire::Role::Client,
        Role::Server => wire::Role::Server,
    }
}

const fn wire_reason(reason: RejectReason) -> wire::RejectReason {
    match reason {
        RejectReason::ProtocolViolation => wire::RejectReason::ProtocolViolation,
        RejectReason::LocalOutOfOrder => wire::RejectReason::LocalOutOfOrder,
        RejectReason::LocalRefused => wire::RejectReason::LocalRefused,
        RejectReason::PeerRefused => wire::RejectReason::PeerRefused,
        RejectReason::LocalDeclined => wire::RejectReason::LocalDeclined,
    }
}

const fn wire_failure(kind: io::ErrorKind) -> wire::IoFailure {
    match kind {
        io::ErrorKind::NetworkDown => wire::IoFailure::NetworkDown,
        io::ErrorKind::NetworkUnreachable => wire::IoFailure::NetworkUnreachable,
        io::ErrorKind::HostUnreachable => wire::IoFailure::HostUnreachable,
        io::ErrorKind::ConnectionReset => wire::IoFailure::ConnectionReset,
        _ => wire::IoFailure::Other,
    }
}

fn from_engine(body: wire::from_engine::Body) -> Vec<u8> {
    prost::Message::encode_to_vec(&wire::FromEngine { body: Some(body) })
}

/// 接続して最初に送るメッセージ。
#[must_use]
pub fn encode_hello(token: &SessionToken) -> Vec<u8> {
    let mut hello = wire::Hello {
        version: VERSION,
        token: token.0.to_vec(),
    };
    let encoded = from_engine(wire::from_engine::Body::Hello(hello.clone()));
    hello.token.zeroize();
    encoded
}

/// 待ち受けを始められなかったことを知らせるメッセージ。
#[must_use]
pub fn encode_start_failed(failure: wire::Failure) -> Vec<u8> {
    from_engine(wire::from_engine::Body::StartFailed(wire::StartFailed {
        failure: failure.into(),
    }))
}

/// 走査の結果を owl へのメッセージ列にする。候補は分割して送り、最後に `done` を立てる。
#[must_use]
pub fn encode_scan_results(request: u64, result: &Result<ScanReport, ScanError>) -> Vec<Vec<u8>> {
    match result {
        Err(error) => vec![from_engine(wire::from_engine::Body::ScanResult(wire::ScanResult {
            request,
            candidates: Vec::new(),
            skipped: 0,
            truncated: false,
            failure: match error {
                ScanError::RootMissing => wire::ScanFailure::RootMissing,
                ScanError::RootNotDirectory => wire::ScanFailure::RootNotDirectory,
                ScanError::RootUnreadable => wire::ScanFailure::RootUnreadable,
                ScanError::InvalidLimits => wire::ScanFailure::InvalidLimits,
            }
            .into(),
            done: true,
        }))],
        Ok(report) => {
            let mut messages = Vec::new();
            let mut chunks: Vec<&[crate::discovery::Candidate]> =
                report.candidates.chunks(SCAN_CHUNK).collect();
            if chunks.is_empty() {
                chunks.push(&[]);
            }
            let last = chunks.len() - 1;
            for (index, chunk) in chunks.into_iter().enumerate() {
                let done = index == last;
                messages.push(from_engine(wire::from_engine::Body::ScanResult(wire::ScanResult {
                    request,
                    candidates: chunk
                        .iter()
                        .map(|candidate| wire::ScanCandidate {
                            locator: candidate.locator.clone(),
                            size: candidate.size,
                            partial_hash: candidate.partial_hash.to_vec(),
                            full_hash: candidate
                                .full_hash
                                .map_or_default(|hash| hash.to_vec()),
                        })
                        .collect(),
                    skipped: if done {
                        u64::try_from(report.skipped.len()).unwrap_or(u64::MAX)
                    } else {
                        0
                    },
                    truncated: done && report.truncated,
                    failure: wire::ScanFailure::Unspecified.into(),
                    done,
                })));
            }
            messages
        },
    }
}

/// 一つの `ScanResult` に載せる候補の数（メッセージの上限を守る）。
const SCAN_CHUNK: usize = 256;

/// 駆動部の知らせを owl へのメッセージにする。
#[must_use]
#[allow(clippy::too_many_lines)]
pub fn encode_event(event: &Event) -> Vec<u8> {
    use wire::from_engine::Body;
    match event {
        Event::AuthChallenge { conn, exporter, role, claimed } => {
            let mut challenge = wire::AuthChallenge {
                conn: conn.0,
                exporter: exporter.as_bytes().to_vec(),
                role: wire_role(*role).into(),
                claimed: claimed.0.to_vec(),
            };
            let encoded = from_engine(Body::AuthChallenge(challenge.clone()));
            challenge.exporter.zeroize();
            encoded
        },
        Event::PeerProof { conn, proof } => {
            from_engine(Body::PeerProof(wire::PeerProof { conn: conn.0, proof: proof.clone() }))
        },
        Event::Authenticated { conn, peer } => {
            from_engine(Body::Authenticated(wire::Authenticated {
                conn: conn.0,
                peer: peer.0.to_vec(),
            }))
        },
        Event::PairPayload { conn, payload } => from_engine(Body::PairPayload(wire::PairPayload {
            conn: conn.0,
            payload: payload.clone(),
        })),
        Event::Closed { conn } => from_engine(Body::Closed(wire::Closed { conn: conn.0 })),
        Event::ManifestAnnounced { conn, origin, seq, hash } => {
            from_engine(Body::ManifestAnnounced(wire::ManifestAnnounced {
                conn: conn.0,
                origin: origin.0.to_vec(),
                seq: *seq,
                hash: hash.as_bytes().to_vec(),
            }))
        },
        Event::InventoryRequest { request } => {
            from_engine(Body::InventoryRequest(wire::InventoryRequest { request: *request }))
        },
        Event::ObjectRequest { request, id } => {
            from_engine(Body::ObjectRequest(wire::ObjectRequest {
                request: *request,
                id: id.to_vec(),
            }))
        },
        Event::ManifestRequest { request } => {
            from_engine(Body::ManifestRequest(wire::ManifestRequest { request: *request }))
        },
        Event::ReceivedObject { conn, from, id, hash, bytes } => {
            from_engine(Body::ReceivedObject(wire::ReceivedObject {
                conn: conn.0,
                from: from.0.to_vec(),
                id: id.to_vec(),
                hash: hash.to_vec(),
                body: bytes.clone(),
            }))
        },
        Event::ReceivedManifest { conn, from, bytes } => {
            from_engine(Body::ReceivedManifest(wire::ReceivedManifest {
                conn: conn.0,
                from: from.0.to_vec(),
                body: bytes.clone(),
            }))
        },
        Event::EvidenceRequest { request, conn, from, evidence, offset } => {
            from_engine(Body::EvidenceRequest(wire::EvidenceRequest {
                request: *request,
                conn: conn.0,
                from: from.0.to_vec(),
                evidence: evidence.to_vec(),
                offset: *offset,
            }))
        },
        Event::EvidenceChunk {
            conn,
            from,
            evidence,
            offset,
            total,
            wrapped,
            nonce,
            ciphertext,
            hash,
        } => from_engine(Body::EvidenceChunk(wire::EvidenceChunk {
            conn: conn.0,
            from: from.0.to_vec(),
            evidence: evidence.to_vec(),
            offset: *offset,
            total: *total,
            wrapped: wrapped.clone(),
            nonce: nonce.clone(),
            ciphertext: ciphertext.clone(),
            hash: hash.to_vec(),
        })),
        Event::EvidenceFailed { peer, evidence, reason } => {
            from_engine(Body::EvidenceFailed(wire::EvidenceFailed {
                peer: peer.0.to_vec(),
                evidence: evidence.to_vec(),
                reason: *reason,
            }))
        },
        Event::LeaseAnnounced { conn, from, announcement } => {
            from_engine(Body::LeaseAnnounced(wire::LeaseAnnounced {
                conn: conn.0,
                from: from.0.to_vec(),
                announcement: announcement.clone(),
            }))
        },
        Event::Telemetry(telemetry) => from_engine(Body::Telemetry(wire_telemetry(*telemetry))),
    }
}

fn wire_telemetry(telemetry: Telemetry) -> wire::Telemetry {
    use wire::TelemetryKind as Kind;
    let mut t = wire::Telemetry::default();
    let kind = match telemetry {
        Telemetry::Listening { addr } => {
            t.address = Some(wire_address(addr));
            Kind::Listening
        },
        Telemetry::Dialing { conn, to } => {
            t.conn = conn.0;
            t.address = Some(wire_address(to));
            Kind::Dialing
        },
        Telemetry::Incoming { conn, from } => {
            t.conn = conn.0;
            t.address = Some(wire_address(from));
            Kind::Incoming
        },
        Telemetry::DialFailed { to } => {
            t.address = Some(wire_address(to));
            Kind::DialFailed
        },
        Telemetry::TooManyConnections { from } => {
            t.address = Some(wire_address(from));
            Kind::TooManyConnections
        },
        Telemetry::Established { conn, role } => {
            t.conn = conn.0;
            t.role = wire_role(role).into();
            Kind::Established
        },
        Telemetry::Authenticated { conn, peer } => {
            t.conn = conn.0;
            t.peer = peer.0.to_vec();
            Kind::Authenticated
        },
        Telemetry::AuthRejected { conn, reason } => {
            t.conn = conn.0;
            t.reason = wire_reason(reason).into();
            Kind::AuthRejected
        },
        Telemetry::StreamRefused { conn, stream } => {
            t.conn = conn.0;
            t.stream = stream;
            Kind::StreamRefused
        },
        Telemetry::Closed { conn } => {
            t.conn = conn.0;
            Kind::Closed
        },
        Telemetry::Announced { seq, peers } => {
            t.seq = seq;
            t.peers = u64::try_from(peers).unwrap_or(u64::MAX);
            Kind::Announced
        },
        Telemetry::GossipHeard { conn, origin, seq } => {
            t.conn = conn.0;
            t.peer = origin.0.to_vec();
            t.seq = seq;
            Kind::GossipHeard
        },
        Telemetry::GossipRefused { conn } => {
            t.conn = conn.0;
            Kind::GossipRefused
        },
        Telemetry::StreamBlocked { conn, stream } => {
            t.conn = conn.0;
            t.stream = stream;
            Kind::StreamBlocked
        },
        Telemetry::SendFailed { kind } => {
            t.failure = wire_failure(kind).into();
            Kind::SendFailed
        },
        Telemetry::ReceiveFailed { kind } => {
            t.failure = wire_failure(kind).into();
            Kind::ReceiveFailed
        },
    };
    t.kind = kind.into();
    t
}

/// 長さを前置したメッセージを一つ読む。区切りで終われば `None`。
///
/// # Errors
///
/// 読み込みに失敗したとき、最大長を超えるとき、途中で終わったとき。
pub async fn read_frame<R: AsyncRead + Unpin>(reader: &mut R) -> Result<Option<Vec<u8>>, IpcError> {
    let mut length = [0_u8; 4];
    let mut filled = 0;
    while filled < length.len() {
        let read = reader
            .read(length.get_mut(filled..).unwrap_or_default())
            .await?;
        if read == 0 {
            return if filled == 0 {
                Ok(None)
            } else {
                Err(IpcError::Io(io::ErrorKind::UnexpectedEof))
            };
        }
        filled += read;
    }
    let length = usize::try_from(u32::from_be_bytes(length)).map_err(|_| IpcError::TooLarge)?;
    if length > MAX_MESSAGE {
        return Err(IpcError::TooLarge);
    }
    let mut message = vec![0_u8; length];
    let _read = reader.read_exact(&mut message).await?;
    Ok(Some(message))
}

/// 長さを前置してメッセージを書き、書いた領域を消す。
///
/// # Errors
///
/// 書き込みに失敗したとき、最大長を超えるとき。
pub async fn write_frame<W: AsyncWrite + Unpin>(
    writer: &mut W,
    mut message: Vec<u8>,
) -> Result<(), IpcError> {
    let written = write_framed(writer, &message).await;
    message.zeroize();
    written
}

async fn write_framed<W: AsyncWrite + Unpin>(
    writer: &mut W,
    message: &[u8],
) -> Result<(), IpcError> {
    if message.len() > MAX_MESSAGE {
        return Err(IpcError::TooLarge);
    }
    let length = u32::try_from(message.len()).map_err(|_| IpcError::TooLarge)?;
    writer.write_all(&length.to_be_bytes()).await?;
    writer.write_all(message).await?;
    writer.flush().await?;
    Ok(())
}

/// owl と駆動部をつなぐ。owl が閉じたら `Ok` で終わる。
///
/// # Errors
///
/// IPC の失敗、順序や値が定義に合わないメッセージ、待ち受けを始められないとき。
pub async fn serve<R, W>(mut reader: R, mut writer: W, token: SessionToken) -> Result<(), IpcError>
where
    R: AsyncRead + Unpin + Send + 'static,
    W: AsyncWrite + Unpin,
{
    write_frame(&mut writer, encode_hello(&token)).await?;
    drop(token);
    let Some(first) = read_frame(&mut reader).await? else {
        return Ok(());
    };
    let Request::Start { peer, listen, discovery } = decode_request(&first)? else {
        return Err(IpcError::OutOfOrder);
    };
    let mut node = match node::start_with_discovery(peer, listen, discovery).await {
        Ok(node) => node,
        Err(e) => {
            let failure = start_failure(&e);
            write_frame(&mut writer, encode_start_failed(failure)).await?;
            return Err(IpcError::StartFailed(failure));
        },
    };
    // 読み込みは取り消せないので別のタスクで行い、確かめた指示だけを受け取る
    let (requests, mut inbox) = mpsc::channel(CHANNEL);
    drop(tokio::spawn(read_requests(reader, requests)));
    let (scans, mut scan_results) = mpsc::channel::<Vec<u8>>(CHANNEL);
    loop {
        tokio::select! {
            request = inbox.recv() => match request {
                Some(Ok(Request::Command(command))) => {
                    if node.commands.send(command.into()).await.is_err() {
                        return Ok(());
                    }
                },
                Some(Ok(Request::Scan { request, root, limits, mode })) => {
                    // 走査は同期・QUIC の駆動を止めないよう別のスレッドで行う。
                    let scans = scans.clone();
                    drop(tokio::task::spawn_blocking(move || {
                        let result = crate::discovery::scan(&root, limits, mode);
                        for message in encode_scan_results(request, &result) {
                            if scans.blocking_send(message).is_err() {
                                return;
                            }
                        }
                    }));
                },
                Some(Ok(Request::Start { .. })) => return Err(IpcError::OutOfOrder),
                Some(Err(e)) => return Err(e),
                None => return Ok(()),
            },
            message = scan_results.recv() => match message {
                Some(message) => write_frame(&mut writer, message).await?,
                None => return Ok(()),
            },
            event = node.events.recv() => match event {
                Some(event) => write_frame(&mut writer, encode_event(&event)).await?,
                None => return Ok(()),
            },
        }
    }
}

/// owl からの指示の待ち行列の長さ。
const CHANNEL: usize = 64;

/// owl からの指示を読み続ける。閉じたら終わり、読めない・順序の合わない指示なら失敗を渡して終わる。
async fn read_requests<R: AsyncRead + Unpin>(
    mut reader: R,
    requests: mpsc::Sender<Result<Request, IpcError>>,
) {
    loop {
        let request = match read_frame(&mut reader).await {
            Ok(Some(bytes)) => match decode_request(&bytes) {
                Ok(Request::Start { .. }) => Err(IpcError::OutOfOrder),
                Ok(request) => Ok(request),
                Err(e) => Err(e),
            },
            Ok(None) => return,
            Err(e) => Err(e),
        };
        let failed = request.is_err();
        if requests.send(request).await.is_err() || failed {
            return;
        }
    }
}

fn start_failure(e: &NodeError) -> wire::Failure {
    match e {
        NodeError::Io(e) => match e.kind() {
            io::ErrorKind::AddrInUse => wire::Failure::AddressInUse,
            io::ErrorKind::AddrNotAvailable => wire::Failure::AddressNotAvailable,
            io::ErrorKind::PermissionDenied => wire::Failure::PermissionDenied,
            _ => wire::Failure::Other,
        },
        NodeError::Tls(_) => wire::Failure::Tls,
    }
}
