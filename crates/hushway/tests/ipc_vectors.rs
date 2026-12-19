//! IPC の符号化の例（`proto/owl/ipc/v1/vectors.txt`）：Haskell の実装と同じ例で、定義どおりに読み書きすることを確かめる。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use std::collections::BTreeMap;
use std::io::ErrorKind;

use hushway::auth::{PeerId, RejectReason, Role};
use hushway::discovery::{
    Candidate, HashMode, ScanError, ScanLimits, ScanReport, SkipReason, Skipped,
};
use hushway::gossip::ManifestHash;
use hushway::ipc::wire::{self, from_engine};
use hushway::ipc::{
    NodeCommand, Request, SessionToken, decode_request, encode_event, encode_hello,
    encode_scan_results, encode_start_failed,
};
use hushway::node::{ConnId, Event, Telemetry};
use prost::Message;

const VECTORS: &str = include_str!("../../../proto/owl/ipc/v1/vectors.txt");

fn unhex(hex: &str) -> Vec<u8> {
    let digits: Vec<u32> = hex
        .chars()
        .map(|c| c.to_digit(16).expect("hex"))
        .collect();
    digits
        .chunks(2)
        .map(|pair| u8::try_from(pair[0] * 16 + pair[1]).expect("a byte"))
        .collect()
}

/// 向き・名前ごとの例。
fn vectors() -> BTreeMap<(String, String), Vec<u8>> {
    VECTORS
        .lines()
        .filter(|line| !line.starts_with('#') && !line.trim().is_empty())
        .map(|line| {
            let parts: Vec<&str> = line.split_whitespace().collect();
            assert_eq!(parts.len(), 3, "{line}");
            ((parts[0].to_owned(), parts[1].to_owned()), unhex(parts[2]))
        })
        .collect()
}

fn vector(direction: &str, name: &str) -> Vec<u8> {
    vectors()
        .remove(&(direction.to_owned(), name.to_owned()))
        .unwrap_or_else(|| panic!("no vector {direction} {name}"))
}

const A1: PeerId = PeerId([0xa1; 16]);
const B0: PeerId = PeerId([0xb0; 16]);

#[test]
#[allow(clippy::too_many_lines)]
fn owl_to_engine_vectors_read_into_the_expected_requests() {
    let hash = |bytes: Vec<u8>| ManifestHash::new(bytes).expect("valid");
    let expected = [
        (
            "start",
            Request::Start {
                peer: PeerId(core::array::from_fn(|i| u8::try_from(i + 1).expect("small"))),
                listen: "0.0.0.0:4433".parse().expect("an address"),
                discovery: Vec::new(),
            },
        ),
        (
            "start-discovery",
            Request::Start {
                peer: PeerId(core::array::from_fn(|i| u8::try_from(i + 1).expect("small"))),
                listen: "0.0.0.0:4433".parse().expect("an address"),
                discovery: vec![0xd0; 32],
            },
        ),
        (
            "connect",
            Request::Command(NodeCommand::Connect("[fe80::1]:4433".parse().expect("an address"))),
        ),
        (
            "auth-proof",
            Request::Command(NodeCommand::AuthProof { conn: ConnId(7), proof: vec![1, 2, 3] }),
        ),
        ("auth-decline", Request::Command(NodeCommand::Decline { conn: ConnId(7) })),
        (
            "peer-verdict-accepted",
            Request::Command(NodeCommand::PeerVerdict { conn: ConnId(7), accepted: true }),
        ),
        (
            "peer-verdict-refused",
            Request::Command(NodeCommand::PeerVerdict { conn: ConnId(7), accepted: false }),
        ),
        (
            "announce",
            Request::Command(NodeCommand::Announce { seq: 300, hash: hash(vec![0xab; 4]) }),
        ),
        (
            "pair-payload",
            Request::Command(NodeCommand::PairPayload { conn: ConnId(7), payload: vec![1, 2, 3] }),
        ),
        (
            "inventory",
            Request::Command(NodeCommand::Inventory {
                request: 9,
                ids: vec![[0xa1; 16], [0xb0; 16]],
            }),
        ),
        (
            "object-data",
            Request::Command(NodeCommand::ObjectData {
                request: 9,
                id: [0xa1; 16],
                bytes: vec![1, 2, 3],
                priority: true,
            }),
        ),
        (
            "object-missing",
            Request::Command(NodeCommand::ObjectMissing { request: 9, id: [0xa1; 16] }),
        ),
        (
            "manifest-data",
            Request::Command(NodeCommand::ManifestData { request: 9, seq: 4, bytes: vec![5, 6] }),
        ),
        (
            "evidence-data",
            Request::Command(NodeCommand::EvidenceData {
                request: 9,
                offset: 10,
                total: 100,
                wrapped: vec![1],
                nonce: vec![2],
                ciphertext: vec![3, 4],
                hash: [0x11; 32],
            }),
        ),
        (
            "evidence-refused",
            Request::Command(NodeCommand::EvidenceRefused { request: 9, reason: 3 }),
        ),
        (
            "fetch-evidence",
            Request::Command(NodeCommand::FetchEvidence {
                peer: B0,
                evidence: [0xc0; 16],
                offset: 10,
            }),
        ),
        ("sync-now", Request::Command(NodeCommand::SyncNow { conn: Some(ConnId(3)) })),
        (
            "lease-announce",
            Request::Command(NodeCommand::AnnounceLease { announcement: vec![1, 2, 3] }),
        ),
        (
            "scan-storage",
            Request::Scan {
                request: 9,
                root: std::path::PathBuf::from("/mnt/nas"),
                limits: ScanLimits {
                    max_entries: 100,
                    max_depth: 4,
                    max_file_bytes: 1024,
                },
                mode: HashMode::Full,
            },
        ),
    ];
    for (name, request) in expected {
        assert_eq!(decode_request(&vector("owl-to-engine", name)), Ok(request), "{name}");
    }
}

#[test]
#[allow(clippy::too_many_lines)]
fn engine_to_owl_vectors_are_what_the_engine_writes() {
    let token =
        SessionToken::from_hex("000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f")
            .expect("a token");
    let hash = |bytes: Vec<u8>| ManifestHash::new(bytes).expect("valid");
    let written = [
        ("hello", encode_hello(&token)),
        ("start-failed", encode_start_failed(wire::Failure::AddressInUse)),
        (
            "peer-proof",
            encode_event(&Event::PeerProof { conn: ConnId(7), proof: vec![4, 5] }),
        ),
        (
            "authenticated",
            encode_event(&Event::Authenticated { conn: ConnId(3), peer: B0 }),
        ),
        ("closed", encode_event(&Event::Closed { conn: ConnId(3) })),
        (
            "pair-payload",
            encode_event(&Event::PairPayload { conn: ConnId(7), payload: vec![1, 2, 3] }),
        ),
        (
            "manifest-announced",
            encode_event(&Event::ManifestAnnounced {
                conn: ConnId(3),
                origin: A1,
                seq: 4,
                hash: hash(vec![7; 4]),
            }),
        ),
        (
            "telemetry-listening",
            encode_event(&Event::Telemetry(Telemetry::Listening {
                addr: "192.168.1.12:4433".parse().expect("an address"),
            })),
        ),
        (
            "telemetry-established",
            encode_event(&Event::Telemetry(Telemetry::Established {
                conn: ConnId(1),
                role: Role::Server,
            })),
        ),
        (
            "telemetry-auth-rejected",
            encode_event(&Event::Telemetry(Telemetry::AuthRejected {
                conn: ConnId(3),
                reason: RejectReason::LocalDeclined,
            })),
        ),
        (
            "telemetry-gossip-heard",
            encode_event(&Event::Telemetry(Telemetry::GossipHeard {
                conn: ConnId(2),
                origin: A1,
                seq: 5,
            })),
        ),
        (
            "telemetry-send-failed",
            encode_event(&Event::Telemetry(Telemetry::SendFailed {
                kind: ErrorKind::NetworkUnreachable,
            })),
        ),
        (
            "telemetry-announced",
            encode_event(&Event::Telemetry(Telemetry::Announced { seq: 4, peers: 2 })),
        ),
        ("inventory-request", encode_event(&Event::InventoryRequest { request: 9 })),
        (
            "object-request",
            encode_event(&Event::ObjectRequest { request: 9, id: [0xa1; 16] }),
        ),
        ("manifest-request", encode_event(&Event::ManifestRequest { request: 9 })),
        (
            "received-object",
            encode_event(&Event::ReceivedObject {
                conn: ConnId(3),
                from: B0,
                id: [0xa1; 16],
                hash: [0x11; 32],
                bytes: vec![1, 2, 3],
            }),
        ),
        (
            "received-manifest",
            encode_event(&Event::ReceivedManifest {
                conn: ConnId(3),
                from: B0,
                bytes: vec![5, 6],
            }),
        ),
        (
            "evidence-request",
            encode_event(&Event::EvidenceRequest {
                request: 9,
                conn: ConnId(3),
                from: B0,
                evidence: [0xc0; 16],
                offset: 10,
            }),
        ),
        (
            "evidence-chunk",
            encode_event(&Event::EvidenceChunk {
                conn: ConnId(3),
                from: B0,
                evidence: [0xc0; 16],
                offset: 10,
                total: 100,
                wrapped: vec![1],
                nonce: vec![2],
                ciphertext: vec![3, 4],
                hash: [0x11; 32],
            }),
        ),
        (
            "lease-announced",
            encode_event(&Event::LeaseAnnounced {
                conn: ConnId(3),
                from: A1,
                announcement: vec![1, 2, 3],
            }),
        ),
        (
            "evidence-failed",
            encode_event(&Event::EvidenceFailed {
                peer: B0,
                evidence: [0xc0; 16],
                reason: 3,
            }),
        ),
        (
            "scan-result",
            encode_scan_results(
                9,
                &Ok(ScanReport {
                    candidates: vec![Candidate {
                        locator: "a.bin".to_owned(),
                        size: 5,
                        partial_hash: [0x11; 32],
                        full_hash: Some([0x22; 32]),
                    }],
                    skipped: vec![
                        Skipped {
                            locator: "x".to_owned(),
                            reason: SkipReason::Symlink,
                        },
                        Skipped {
                            locator: "y".to_owned(),
                            reason: SkipReason::Unreadable,
                        },
                    ],
                    truncated: true,
                }),
            )
            .into_iter()
            .next()
            .expect("one message"),
        ),
        (
            "scan-failed",
            encode_scan_results(9, &Err(ScanError::RootMissing))
                .into_iter()
                .next()
                .expect("one message"),
        ),
    ];
    for (name, bytes) in written {
        assert_eq!(bytes, vector("engine-to-owl", name), "{name}");
    }
}

#[test]
fn the_auth_challenge_vector_has_the_defined_fields() {
    // Exporter の値は接続からしか作れないので、定義を写した型で読んで確かめる
    let message =
        wire::FromEngine::decode(&vector("engine-to-owl", "auth-challenge")[..]).expect("decodes");
    assert_eq!(
        message.body,
        Some(from_engine::Body::AuthChallenge(wire::AuthChallenge {
            conn: 7,
            exporter: vec![0xee; 32],
            role: i32::from(wire::Role::Server),
            claimed: vec![0xa1; 16],
        }))
    );
}

#[test]
fn every_vector_is_checked() {
    assert_eq!(vectors().len(), 44, "add a check when a vector is added");
}
