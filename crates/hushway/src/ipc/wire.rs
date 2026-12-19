//! `proto/owl/ipc/v1/ipc.proto` を写した型（prost の derive で符号化する）。
//!
//! 欄の番号と型は定義と一致させる。一致は `proto/owl/ipc/v1/vectors.txt` の符号化の例で確かめる。
//! ここの値は検証前の外部入力で、[`super`] の型付きの値に変換するときに確かめる。

#![allow(missing_docs, reason = "ipc.proto の各欄の説明を参照する")]

/// アドレス。
#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct SocketAddress {
    #[prost(bytes = "vec", tag = "1")]
    pub ip: Vec<u8>,
    #[prost(uint32, tag = "2")]
    pub port: u32,
}

/// 接続上の役割。
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, prost::Enumeration)]
#[repr(i32)]
pub enum Role {
    Unspecified = 0,
    Client = 1,
    Server = 2,
}

/// owl → engine。
#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ToEngine {
    #[prost(
        oneof = "to_engine::Body",
        tags = "1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17"
    )]
    pub body: Option<to_engine::Body>,
}

/// [`ToEngine`] の中身。
pub mod to_engine {
    #![allow(missing_docs, reason = "ipc.proto の各欄の説明を参照する")]

    /// 中身の種類。
    #[derive(Clone, PartialEq, Eq, prost::Oneof)]
    pub enum Body {
        #[prost(message, tag = "1")]
        Start(super::Start),
        #[prost(message, tag = "2")]
        Connect(super::Connect),
        #[prost(message, tag = "3")]
        AuthProof(super::AuthProof),
        #[prost(message, tag = "4")]
        AuthDecline(super::AuthDecline),
        #[prost(message, tag = "5")]
        PeerVerdict(super::PeerVerdict),
        #[prost(message, tag = "6")]
        Announce(super::Announce),
        #[prost(message, tag = "7")]
        PairPayload(super::PairPayload),
        #[prost(message, tag = "8")]
        Inventory(super::Inventory),
        #[prost(message, tag = "9")]
        ObjectData(super::ObjectData),
        #[prost(message, tag = "10")]
        ObjectMissing(super::ObjectMissing),
        #[prost(message, tag = "11")]
        ManifestData(super::ManifestData),
        #[prost(message, tag = "12")]
        EvidenceData(super::EvidenceData),
        #[prost(message, tag = "13")]
        EvidenceRefused(super::EvidenceRefused),
        #[prost(message, tag = "14")]
        FetchEvidence(super::FetchEvidence),
        #[prost(message, tag = "15")]
        SyncNow(super::SyncNow),
        #[prost(message, tag = "16")]
        LeaseAnnounce(super::LeaseAnnounce),
        #[prost(message, tag = "17")]
        ScanStorage(super::ScanStorage),
    }
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Start {
    #[prost(bytes = "vec", tag = "1")]
    pub peer_id: Vec<u8>,
    #[prost(message, optional, tag = "2")]
    pub listen: Option<SocketAddress>,
    #[prost(bytes = "vec", tag = "3")]
    pub discovery: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Connect {
    #[prost(message, optional, tag = "1")]
    pub to: Option<SocketAddress>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct AuthProof {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub proof: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct AuthDecline {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct PeerVerdict {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bool, tag = "2")]
    pub accepted: bool,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Announce {
    #[prost(uint64, tag = "1")]
    pub seq: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub hash: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Inventory {
    #[prost(uint64, tag = "1")]
    pub request: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub ids: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ObjectData {
    #[prost(uint64, tag = "1")]
    pub request: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub id: Vec<u8>,
    #[prost(bytes = "vec", tag = "3")]
    pub body: Vec<u8>,
    /// 構成員の変更・鍵の更新を含む Tx か（9.11.5 の優先クラス）
    #[prost(bool, tag = "4")]
    pub priority: bool,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ObjectMissing {
    #[prost(uint64, tag = "1")]
    pub request: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub id: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ManifestData {
    #[prost(uint64, tag = "1")]
    pub request: u64,
    #[prost(uint64, tag = "2")]
    pub seq: u64,
    #[prost(bytes = "vec", tag = "3")]
    pub body: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct EvidenceData {
    #[prost(uint64, tag = "1")]
    pub request: u64,
    #[prost(uint64, tag = "2")]
    pub offset: u64,
    #[prost(uint64, tag = "3")]
    pub total: u64,
    #[prost(bytes = "vec", tag = "4")]
    pub wrapped: Vec<u8>,
    #[prost(bytes = "vec", tag = "5")]
    pub nonce: Vec<u8>,
    #[prost(bytes = "vec", tag = "6")]
    pub ciphertext: Vec<u8>,
    #[prost(bytes = "vec", tag = "7")]
    pub hash: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct EvidenceRefused {
    #[prost(uint64, tag = "1")]
    pub request: u64,
    #[prost(uint64, tag = "2")]
    pub reason: u64,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct FetchEvidence {
    #[prost(bytes = "vec", tag = "1")]
    pub peer: Vec<u8>,
    #[prost(bytes = "vec", tag = "2")]
    pub evidence: Vec<u8>,
    #[prost(uint64, tag = "3")]
    pub offset: u64,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct SyncNow {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct LeaseAnnounce {
    #[prost(bytes = "vec", tag = "1")]
    pub announcement: Vec<u8>,
}

/// engine → owl。
#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct FromEngine {
    #[prost(
        oneof = "from_engine::Body",
        tags = "1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19"
    )]
    pub body: Option<from_engine::Body>,
}

/// [`FromEngine`] の中身。
pub mod from_engine {
    #![allow(missing_docs, reason = "ipc.proto の各欄の説明を参照する")]

    /// 中身の種類。
    #[derive(Clone, PartialEq, Eq, prost::Oneof)]
    pub enum Body {
        #[prost(message, tag = "1")]
        Hello(super::Hello),
        #[prost(message, tag = "2")]
        StartFailed(super::StartFailed),
        #[prost(message, tag = "3")]
        AuthChallenge(super::AuthChallenge),
        #[prost(message, tag = "4")]
        PeerProof(super::PeerProof),
        #[prost(message, tag = "5")]
        Authenticated(super::Authenticated),
        #[prost(message, tag = "6")]
        Closed(super::Closed),
        #[prost(message, tag = "7")]
        ManifestAnnounced(super::ManifestAnnounced),
        #[prost(message, tag = "8")]
        Telemetry(super::Telemetry),
        #[prost(message, tag = "9")]
        PairPayload(super::PairPayload),
        #[prost(message, tag = "10")]
        InventoryRequest(super::InventoryRequest),
        #[prost(message, tag = "11")]
        ObjectRequest(super::ObjectRequest),
        #[prost(message, tag = "12")]
        ManifestRequest(super::ManifestRequest),
        #[prost(message, tag = "13")]
        ReceivedObject(super::ReceivedObject),
        #[prost(message, tag = "14")]
        ReceivedManifest(super::ReceivedManifest),
        #[prost(message, tag = "15")]
        EvidenceRequest(super::EvidenceRequest),
        #[prost(message, tag = "16")]
        EvidenceChunk(super::EvidenceChunk),
        #[prost(message, tag = "17")]
        EvidenceFailed(super::EvidenceFailed),
        #[prost(message, tag = "18")]
        LeaseAnnounced(super::LeaseAnnounced),
        #[prost(message, tag = "19")]
        ScanResult(super::ScanResult),
    }
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Hello {
    #[prost(uint32, tag = "1")]
    pub version: u32,
    #[prost(bytes = "vec", tag = "2")]
    pub token: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct StartFailed {
    #[prost(enumeration = "Failure", tag = "1")]
    pub failure: i32,
}

/// 待ち受けを始められなかった理由。
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, prost::Enumeration)]
#[repr(i32)]
pub enum Failure {
    Unspecified = 0,
    AddressInUse = 1,
    AddressNotAvailable = 2,
    PermissionDenied = 3,
    Tls = 4,
    Other = 5,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct AuthChallenge {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub exporter: Vec<u8>,
    #[prost(enumeration = "Role", tag = "3")]
    pub role: i32,
    #[prost(bytes = "vec", tag = "4")]
    pub claimed: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct PeerProof {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub proof: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Authenticated {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub peer: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Closed {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ManifestAnnounced {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub origin: Vec<u8>,
    #[prost(uint64, tag = "3")]
    pub seq: u64,
    #[prost(bytes = "vec", tag = "4")]
    pub hash: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Telemetry {
    #[prost(enumeration = "TelemetryKind", tag = "1")]
    pub kind: i32,
    #[prost(uint64, tag = "2")]
    pub conn: u64,
    #[prost(message, optional, tag = "3")]
    pub address: Option<SocketAddress>,
    #[prost(enumeration = "Role", tag = "4")]
    pub role: i32,
    #[prost(bytes = "vec", tag = "5")]
    pub peer: Vec<u8>,
    #[prost(enumeration = "RejectReason", tag = "6")]
    pub reason: i32,
    #[prost(uint64, tag = "7")]
    pub stream: u64,
    #[prost(uint64, tag = "8")]
    pub seq: u64,
    #[prost(uint64, tag = "9")]
    pub peers: u64,
    #[prost(enumeration = "IoFailure", tag = "10")]
    pub failure: i32,
}

/// テレメトリの種類。
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, prost::Enumeration)]
#[repr(i32)]
pub enum TelemetryKind {
    Unspecified = 0,
    Listening = 1,
    Dialing = 2,
    Incoming = 3,
    DialFailed = 4,
    TooManyConnections = 5,
    Established = 6,
    Authenticated = 7,
    AuthRejected = 8,
    StreamRefused = 9,
    Closed = 10,
    Announced = 11,
    GossipHeard = 12,
    GossipRefused = 13,
    StreamBlocked = 14,
    SendFailed = 15,
    ReceiveFailed = 16,
}

/// 認証を拒否した理由。
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, prost::Enumeration)]
#[repr(i32)]
pub enum RejectReason {
    Unspecified = 0,
    ProtocolViolation = 1,
    LocalOutOfOrder = 2,
    LocalRefused = 3,
    PeerRefused = 4,
    LocalDeclined = 5,
}

/// 送受信の失敗の種類。
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, prost::Enumeration)]
#[repr(i32)]
pub enum IoFailure {
    Unspecified = 0,
    NetworkDown = 1,
    NetworkUnreachable = 2,
    HostUnreachable = 3,
    ConnectionReset = 4,
    Other = 5,
}

/// 認証の後のペアリングの受け渡し（9.10.3）。両方向で同じ形。
#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct PairPayload {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub payload: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct InventoryRequest {
    #[prost(uint64, tag = "1")]
    pub request: u64,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ObjectRequest {
    #[prost(uint64, tag = "1")]
    pub request: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub id: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ManifestRequest {
    #[prost(uint64, tag = "1")]
    pub request: u64,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ReceivedObject {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub from: Vec<u8>,
    #[prost(bytes = "vec", tag = "3")]
    pub id: Vec<u8>,
    #[prost(bytes = "vec", tag = "4")]
    pub hash: Vec<u8>,
    #[prost(bytes = "vec", tag = "5")]
    pub body: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ReceivedManifest {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub from: Vec<u8>,
    #[prost(bytes = "vec", tag = "3")]
    pub body: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct EvidenceRequest {
    #[prost(uint64, tag = "1")]
    pub request: u64,
    #[prost(uint64, tag = "2")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "3")]
    pub from: Vec<u8>,
    #[prost(bytes = "vec", tag = "4")]
    pub evidence: Vec<u8>,
    #[prost(uint64, tag = "5")]
    pub offset: u64,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct EvidenceChunk {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub from: Vec<u8>,
    #[prost(bytes = "vec", tag = "3")]
    pub evidence: Vec<u8>,
    #[prost(uint64, tag = "4")]
    pub offset: u64,
    #[prost(uint64, tag = "5")]
    pub total: u64,
    #[prost(bytes = "vec", tag = "6")]
    pub wrapped: Vec<u8>,
    #[prost(bytes = "vec", tag = "7")]
    pub nonce: Vec<u8>,
    #[prost(bytes = "vec", tag = "8")]
    pub ciphertext: Vec<u8>,
    #[prost(bytes = "vec", tag = "9")]
    pub hash: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct EvidenceFailed {
    #[prost(bytes = "vec", tag = "1")]
    pub peer: Vec<u8>,
    #[prost(bytes = "vec", tag = "2")]
    pub evidence: Vec<u8>,
    #[prost(uint64, tag = "3")]
    pub reason: u64,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct LeaseAnnounced {
    #[prost(uint64, tag = "1")]
    pub conn: u64,
    #[prost(bytes = "vec", tag = "2")]
    pub from: Vec<u8>,
    #[prost(bytes = "vec", tag = "3")]
    pub announcement: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ScanStorage {
    #[prost(uint64, tag = "1")]
    pub request: u64,
    #[prost(string, tag = "2")]
    pub root: String,
    #[prost(uint64, tag = "3")]
    pub max_entries: u64,
    #[prost(uint32, tag = "4")]
    pub max_depth: u32,
    #[prost(uint64, tag = "5")]
    pub max_file_bytes: u64,
    #[prost(bool, tag = "6")]
    pub full_hash: bool,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ScanCandidate {
    #[prost(string, tag = "1")]
    pub locator: String,
    #[prost(uint64, tag = "2")]
    pub size: u64,
    #[prost(bytes = "vec", tag = "3")]
    pub partial_hash: Vec<u8>,
    #[prost(bytes = "vec", tag = "4")]
    pub full_hash: Vec<u8>,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ScanResult {
    #[prost(uint64, tag = "1")]
    pub request: u64,
    #[prost(message, repeated, tag = "2")]
    pub candidates: Vec<ScanCandidate>,
    #[prost(uint64, tag = "3")]
    pub skipped: u64,
    #[prost(bool, tag = "4")]
    pub truncated: bool,
    #[prost(enumeration = "ScanFailure", tag = "5")]
    pub failure: i32,
    #[prost(bool, tag = "6")]
    pub done: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, prost::Enumeration)]
#[repr(i32)]
pub enum ScanFailure {
    Unspecified = 0,
    RootMissing = 1,
    RootNotDirectory = 2,
    RootUnreadable = 3,
    InvalidLimits = 4,
}
