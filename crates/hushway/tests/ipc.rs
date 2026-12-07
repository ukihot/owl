//! owl との IPC（設計書 9.9.3・9.9.4、`proto/owl/ipc/v1/ipc.proto`）。
//!
//! owl の役は偽物（メッセージを prost で直接組み立てて読む）が務める。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use std::net::SocketAddr;
use std::time::Duration;

use hushway::auth::{PeerId, RejectReason};
use hushway::gossip::ManifestHash;
use hushway::ipc::wire::{self, from_engine, to_engine};
use hushway::ipc::{
    self, IpcError, MAX_MESSAGE, NodeCommand, Request, SessionToken, VERSION, decode_request,
    encode_event, read_frame, write_frame,
};
use hushway::node::{ConnId, Event, Telemetry};
use prost::Message;
use tokio::io::{AsyncWriteExt, DuplexStream, ReadHalf, WriteHalf, duplex, split};
use tokio::time::timeout;

type TestResult<T = ()> = Result<T, Box<dyn std::error::Error + Send + Sync>>;

const TOKEN_HEX: &str = "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f";
const LIMIT: Duration = Duration::from_secs(10);
const ALICE: PeerId = PeerId([0xa1; 16]);
const BOB: PeerId = PeerId([0xb0; 16]);

fn token() -> SessionToken {
    SessionToken::from_hex(TOKEN_HEX).expect("a valid token")
}

fn address(addr: SocketAddr) -> wire::SocketAddress {
    let ip = match addr.ip() {
        std::net::IpAddr::V4(v4) => v4.octets().to_vec(),
        std::net::IpAddr::V6(v6) => v6.octets().to_vec(),
    };
    wire::SocketAddress { ip, port: u32::from(addr.port()) }
}

fn request(body: to_engine::Body) -> Vec<u8> {
    wire::ToEngine { body: Some(body) }.encode_to_vec()
}

fn start(peer: PeerId, listen: SocketAddr) -> Vec<u8> {
    request(to_engine::Body::Start(wire::Start {
        peer_id: peer.0.to_vec(),
        listen: Some(address(listen)),
    }))
}

fn local() -> SocketAddr {
    "127.0.0.1:0".parse().expect("an address")
}

// ---- セッショントークン ----

#[test]
fn nfr_sec_012_a_session_token_is_exactly_64_hex_digits() {
    assert!(SessionToken::from_hex(TOKEN_HEX).is_some());
    assert!(SessionToken::from_hex(&TOKEN_HEX.to_uppercase()).is_some());
    assert!(SessionToken::from_hex(TOKEN_HEX.get(..62).expect("ascii")).is_none());
    assert!(SessionToken::from_hex(&format!("{TOKEN_HEX}00")).is_none());
    assert!(SessionToken::from_hex(&TOKEN_HEX.replace('0', "g")).is_none());
    assert!(SessionToken::from_hex("").is_none());
}

#[test]
fn the_session_token_is_not_shown_in_debug_output() {
    assert_eq!(format!("{:?}", token()), "SessionToken(..)");
}

#[test]
fn hello_carries_the_version_and_the_token() {
    let hello = wire::FromEngine::decode(&ipc::encode_hello(&token())[..]).expect("decodes");
    let Some(from_engine::Body::Hello(hello)) = hello.body else {
        panic!("a hello");
    };
    assert_eq!(hello.version, VERSION);
    assert_eq!(hello.token, (0..32).collect::<Vec<u8>>());
}

// ---- owl → engine の検証 ----

#[test]
fn every_request_is_read_into_its_typed_value() -> TestResult {
    let to: SocketAddr = "[fe80::1]:4433".parse()?;
    assert_eq!(
        decode_request(&start(ALICE, "0.0.0.0:4433".parse()?))?,
        Request::Start {
            peer: ALICE,
            listen: "0.0.0.0:4433".parse()?
        }
    );
    assert_eq!(
        decode_request(&request(to_engine::Body::Connect(wire::Connect {
            to: Some(address(to))
        })))?,
        Request::Command(NodeCommand::Connect(to))
    );
    assert_eq!(
        decode_request(&request(to_engine::Body::AuthProof(wire::AuthProof {
            conn: 7,
            proof: vec![1, 2, 3],
        })))?,
        Request::Command(NodeCommand::AuthProof { conn: ConnId(7), proof: vec![1, 2, 3] })
    );
    assert_eq!(
        decode_request(&request(to_engine::Body::AuthDecline(wire::AuthDecline { conn: 7 })))?,
        Request::Command(NodeCommand::Decline { conn: ConnId(7) })
    );
    assert_eq!(
        decode_request(&request(to_engine::Body::PeerVerdict(wire::PeerVerdict {
            conn: 7,
            accepted: true,
        })))?,
        Request::Command(NodeCommand::PeerVerdict { conn: ConnId(7), accepted: true })
    );
    assert_eq!(
        decode_request(&request(to_engine::Body::Announce(wire::Announce {
            seq: 9,
            hash: vec![0xab; 32],
        })))?,
        Request::Command(NodeCommand::Announce {
            seq: 9,
            hash: ManifestHash::new(vec![0xab; 32]).expect("valid"),
        })
    );
    Ok(())
}

#[test]
fn nfr_sec_014_requests_with_wrong_lengths_or_missing_parts_are_refused() {
    let bad = [
        // 中身がない・壊れている
        wire::ToEngine { body: None }.encode_to_vec(),
        vec![0xff, 0xff, 0xff],
        // Peer ID が 16 バイトでない
        request(to_engine::Body::Start(wire::Start {
            peer_id: vec![1; 15],
            listen: Some(address(local())),
        })),
        // 待ち受けるアドレスがない・壊れている
        request(to_engine::Body::Start(wire::Start { peer_id: vec![1; 16], listen: None })),
        request(to_engine::Body::Start(wire::Start {
            peer_id: vec![1; 16],
            listen: Some(wire::SocketAddress { ip: vec![127, 0, 0], port: 1 }),
        })),
        request(to_engine::Body::Connect(wire::Connect {
            to: Some(wire::SocketAddress { ip: vec![127, 0, 0, 1], port: 65_536 }),
        })),
        request(to_engine::Body::Connect(wire::Connect { to: None })),
        // 証明が長すぎる
        request(to_engine::Body::AuthProof(wire::AuthProof { conn: 1, proof: vec![0; 1025] })),
        // Manifest の hash が空・長すぎる
        request(to_engine::Body::Announce(wire::Announce { seq: 1, hash: Vec::new() })),
        request(to_engine::Body::Announce(wire::Announce { seq: 1, hash: vec![0; 65] })),
    ];
    for (i, bytes) in bad.iter().enumerate() {
        assert_eq!(decode_request(bytes), Err(IpcError::Malformed), "case {i}");
    }
}

#[test]
fn a_proof_of_the_maximum_length_is_accepted() {
    let bytes =
        request(to_engine::Body::AuthProof(wire::AuthProof { conn: 1, proof: vec![0; 1024] }));
    assert!(decode_request(&bytes).is_ok());
}

// ---- engine → owl ----

fn telemetry_of(event: &Event) -> wire::Telemetry {
    match wire::FromEngine::decode(&encode_event(event)[..])
        .expect("decodes")
        .body
    {
        Some(from_engine::Body::Telemetry(t)) => t,
        other => panic!("telemetry expected, got {other:?}"),
    }
}

#[test]
fn telemetry_carries_typed_values_only() {
    let listening = telemetry_of(&Event::Telemetry(Telemetry::Listening {
        addr: "192.168.1.12:4433".parse().expect("an address"),
    }));
    assert_eq!(listening.kind, i32::from(wire::TelemetryKind::Listening));
    assert_eq!(
        listening.address,
        Some(wire::SocketAddress { ip: vec![192, 168, 1, 12], port: 4433 })
    );
    let declined = telemetry_of(&Event::Telemetry(Telemetry::AuthRejected {
        conn: ConnId(3),
        reason: RejectReason::LocalDeclined,
    }));
    assert_eq!(
        (declined.kind, declined.conn, declined.reason),
        (
            i32::from(wire::TelemetryKind::AuthRejected),
            3,
            i32::from(wire::RejectReason::LocalDeclined)
        )
    );
    let failed = telemetry_of(&Event::Telemetry(Telemetry::SendFailed {
        kind: std::io::ErrorKind::NetworkUnreachable,
    }));
    assert_eq!(failed.failure, i32::from(wire::IoFailure::NetworkUnreachable));
    let other = telemetry_of(&Event::Telemetry(Telemetry::ReceiveFailed {
        kind: std::io::ErrorKind::PermissionDenied,
    }));
    assert_eq!(other.failure, i32::from(wire::IoFailure::Other));
    let heard = telemetry_of(&Event::Telemetry(Telemetry::GossipHeard {
        conn: ConnId(2),
        origin: ALICE,
        seq: 5,
    }));
    assert_eq!((heard.peer, heard.seq), (ALICE.0.to_vec(), 5));
}

// ---- 枠 ----

#[tokio::test]
async fn frames_round_trip_and_end_cleanly_at_a_boundary() -> TestResult {
    let (mut a, mut b) = duplex(1024);
    write_frame(&mut a, vec![1, 2, 3]).await?;
    write_frame(&mut a, Vec::new()).await?;
    drop(a);
    assert_eq!(read_frame(&mut b).await?, Some(vec![1, 2, 3]));
    assert_eq!(read_frame(&mut b).await?, Some(Vec::new()));
    assert_eq!(read_frame(&mut b).await?, None);
    Ok(())
}

#[tokio::test]
async fn nfr_sec_014_an_oversized_length_is_refused_before_reading_the_body() -> TestResult {
    let (mut a, mut b) = duplex(64);
    let too_long = u32::try_from(MAX_MESSAGE + 1)?;
    a.write_all(&too_long.to_be_bytes()).await?;
    // 本体を待たずに拒否する（待てば時間切れになる）
    assert_eq!(
        timeout(Duration::from_secs(5), read_frame(&mut b)).await?,
        Err(IpcError::TooLarge)
    );
    let (mut a, mut b) = duplex(64);
    let exactly = u32::try_from(MAX_MESSAGE)?;
    a.write_all(&exactly.to_be_bytes()).await?;
    drop(a);
    assert_eq!(
        read_frame(&mut b).await,
        Err(IpcError::Io(std::io::ErrorKind::UnexpectedEof)),
        "the maximum is allowed, so it waits for the body"
    );
    Ok(())
}

#[tokio::test]
async fn a_frame_cut_short_is_an_error_not_an_end() -> TestResult {
    let (mut a, mut b) = duplex(64);
    a.write_all(&[0, 0]).await?;
    drop(a);
    assert_eq!(read_frame(&mut b).await, Err(IpcError::Io(std::io::ErrorKind::UnexpectedEof)));
    Ok(())
}

// ---- serve ----

/// 偽の owl の側の口。
struct Owl {
    reader: ReadHalf<DuplexStream>,
    writer: WriteHalf<DuplexStream>,
}

impl Owl {
    async fn send(&mut self, bytes: Vec<u8>) -> TestResult {
        write_frame(&mut self.writer, bytes).await?;
        Ok(())
    }

    async fn next(&mut self) -> TestResult<Option<from_engine::Body>> {
        let frame = timeout(LIMIT, read_frame(&mut self.reader)).await??;
        Ok(match frame {
            Some(bytes) => wire::FromEngine::decode(&bytes[..])?.body,
            None => None,
        })
    }

    /// 条件に合う知らせまで読み進める。
    async fn until(
        &mut self,
        wanted: impl Fn(&from_engine::Body) -> bool,
    ) -> TestResult<from_engine::Body> {
        loop {
            match self.next().await? {
                Some(body) if wanted(&body) => return Ok(body),
                Some(_) => {},
                None => return Err("the engine closed".into()),
            }
        }
    }
}

/// hushway の serve を走らせ、偽の owl の口を返す。
fn engine() -> (Owl, tokio::task::JoinHandle<Result<(), IpcError>>) {
    let (owl_side, engine_side) = duplex(64 * 1024);
    let (engine_reader, engine_writer) = split(engine_side);
    let served = tokio::spawn(ipc::serve(engine_reader, engine_writer, token()));
    let (reader, writer) = split(owl_side);
    (Owl { reader, writer }, served)
}

fn is_listening(body: &from_engine::Body) -> bool {
    matches!(body, from_engine::Body::Telemetry(t) if t.kind == i32::from(wire::TelemetryKind::Listening))
}

#[tokio::test]
async fn nfr_sec_012_the_engine_says_hello_first_and_listens_only_after_start() -> TestResult {
    let (mut owl, served) = engine();
    let Some(from_engine::Body::Hello(hello)) = owl.next().await? else {
        panic!("hello comes first");
    };
    assert_eq!((hello.version, hello.token.len()), (VERSION, 32));
    owl.send(start(ALICE, local())).await?;
    let _listening = owl.until(is_listening).await?;
    drop(owl);
    assert_eq!(timeout(LIMIT, served).await??, Ok(()), "the engine ends when owl closes");
    Ok(())
}

#[tokio::test]
async fn nfr_sec_014_a_command_before_start_or_a_second_start_ends_the_session() -> TestResult {
    let (mut owl, served) = engine();
    let _hello = owl.next().await?;
    owl.send(request(to_engine::Body::AuthDecline(wire::AuthDecline { conn: 0 })))
        .await?;
    assert_eq!(timeout(LIMIT, served).await??, Err(IpcError::OutOfOrder));

    let (mut owl, served) = engine();
    let _hello = owl.next().await?;
    owl.send(start(ALICE, local())).await?;
    let _listening = owl.until(is_listening).await?;
    owl.send(start(ALICE, local())).await?;
    assert_eq!(timeout(LIMIT, served).await??, Err(IpcError::OutOfOrder));
    Ok(())
}

#[tokio::test]
async fn nfr_sec_014_a_malformed_request_ends_the_session() -> TestResult {
    let (mut owl, served) = engine();
    let _hello = owl.next().await?;
    owl.send(vec![0xff, 0xff]).await?;
    assert_eq!(timeout(LIMIT, served).await??, Err(IpcError::Malformed));
    Ok(())
}

#[tokio::test]
async fn an_address_in_use_is_reported_as_a_failure_to_start() -> TestResult {
    let taken = std::net::UdpSocket::bind("127.0.0.1:0")?;
    let (mut owl, served) = engine();
    let _hello = owl.next().await?;
    owl.send(start(ALICE, taken.local_addr()?))
        .await?;
    let Some(from_engine::Body::StartFailed(failed)) = owl.next().await? else {
        panic!("start fails");
    };
    assert_eq!(failed.failure, i32::from(wire::Failure::AddressInUse));
    assert_eq!(
        timeout(LIMIT, served).await??,
        Err(IpcError::StartFailed(wire::Failure::AddressInUse))
    );
    Ok(())
}

/// 偽の owl として認証に答える（Exporter の値と自分の Peer ID を連結したものを証明とする）。
async fn authenticate(owl: &mut Owl, me: PeerId) -> TestResult<u64> {
    let mut expected: Option<Vec<u8>> = None;
    loop {
        match owl.next().await? {
            Some(from_engine::Body::AuthChallenge(c)) => {
                assert_eq!(c.exporter.len(), 32);
                owl.send(request(to_engine::Body::AuthProof(wire::AuthProof {
                    conn: c.conn,
                    proof: [c.exporter.clone(), me.0.to_vec()].concat(),
                })))
                .await?;
                expected = Some([c.exporter, c.claimed].concat());
            },
            Some(from_engine::Body::PeerProof(p)) => {
                let expected = expected.clone().ok_or("challenge first")?;
                owl.send(request(to_engine::Body::PeerVerdict(wire::PeerVerdict {
                    conn: p.conn,
                    accepted: p.proof == expected,
                })))
                .await?;
            },
            Some(from_engine::Body::Authenticated(a)) => return Ok(a.conn),
            Some(_) => {},
            None => return Err("the engine closed".into()),
        }
    }
}

#[tokio::test]
async fn fr_syn_003_fr_syn_004_two_engines_authenticate_and_gossip_through_owl() -> TestResult {
    let (mut alice, _a) = engine();
    let (mut bob, _b) = engine();
    let _hello = alice.next().await?;
    let _hello = bob.next().await?;
    alice.send(start(ALICE, local())).await?;
    bob.send(start(BOB, local())).await?;
    let Some(from_engine::Body::Telemetry(listening)) = bob.until(is_listening).await.ok() else {
        panic!("bob listens");
    };
    let bob_addr = listening.address.ok_or("an address")?;
    let _listening = alice.until(is_listening).await?;
    alice
        .send(request(to_engine::Body::Connect(wire::Connect { to: Some(bob_addr) })))
        .await?;
    let (alice_conn, _bob_conn) =
        tokio::join!(authenticate(&mut alice, ALICE), authenticate(&mut bob, BOB));
    let _alice_conn = alice_conn?;
    alice
        .send(request(to_engine::Body::Announce(wire::Announce { seq: 4, hash: vec![7; 32] })))
        .await?;
    let announced = bob
        .until(|b| matches!(b, from_engine::Body::ManifestAnnounced(_)))
        .await?;
    let from_engine::Body::ManifestAnnounced(m) = announced else {
        panic!("an announcement");
    };
    assert_eq!((m.origin, m.seq, m.hash), (ALICE.0.to_vec(), 4, vec![7; 32]));
    Ok(())
}
