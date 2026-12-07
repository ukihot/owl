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
use hushway::gossip::ManifestHash;
use hushway::ipc::wire::{self, from_engine};
use hushway::ipc::{
    NodeCommand, Request, SessionToken, decode_request, encode_event, encode_hello,
    encode_start_failed,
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
fn owl_to_engine_vectors_read_into_the_expected_requests() {
    let hash = |bytes: Vec<u8>| ManifestHash::new(bytes).expect("valid");
    let expected = [
        (
            "start",
            Request::Start {
                peer: PeerId(core::array::from_fn(|i| u8::try_from(i + 1).expect("small"))),
                listen: "0.0.0.0:4433".parse().expect("an address"),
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
    ];
    for (name, request) in expected {
        assert_eq!(decode_request(&vector("owl-to-engine", name)), Ok(request), "{name}");
    }
}

#[test]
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
    assert_eq!(vectors().len(), 20, "add a check when a vector is added");
}
