//! 1 つの UDP ソケットで複数の QUIC 接続を待ち受け・接続する駆動部（設計書 9.10）。
//!
//! localhost で端末を実際につなぎ、owl の役は偽物（Exporter の値と自分の Peer ID を連結したものを証明とし、
//! 相手の証明が自分の Exporter の値と相手が名乗る Peer ID に一致するかを判定する）が務める。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use std::collections::HashMap;
use std::net::SocketAddr;
use std::ops::RangeInclusive;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use hushway::auth::{PeerId, RejectReason, Role};
use hushway::gossip::ManifestHash;
use hushway::node::{self, Command, ConnId, Event, Node, Telemetry};
use hushway::tls;
use tokio::net::UdpSocket;
use tokio::sync::watch;
use tokio::time::{Instant, timeout};

type TestResult<T = ()> = Result<T, Box<dyn std::error::Error>>;

const ALICE: PeerId = PeerId([0xa1; 16]);
const BOB: PeerId = PeerId([0xb0; 16]);
const MALLORY: PeerId = PeerId([0x3a; 16]);
const CAROL: PeerId = PeerId([0xc0; 16]);
const LIMIT: Duration = Duration::from_secs(10);

/// 偽の owl の振る舞い。
#[derive(Clone)]
enum Policy {
    /// 正しく証明し、正しく判定する
    Honest,
    /// 相手の証明をすべて拒否する
    RefuseAll,
    /// 最初の接続で作った証明を捕まえ、別の端末・接続でも使い回す
    Replay(Arc<Mutex<Option<Vec<u8>>>>),
    /// 証明を作れないので断る（この端末が登録されていない）
    Decline,
}

/// 偽の owl が見たもの。
#[derive(Default)]
struct Log {
    exporters: HashMap<ConnId, Vec<u8>>,
    authenticated: Vec<PeerId>,
    closed: usize,
    telemetry: Vec<Telemetry>,
    /// owl に知らされた告知（端末・seq）
    announced: Vec<(PeerId, u64)>,
}

impl Log {
    fn saw(&self, wanted: impl Fn(&Telemetry) -> bool) -> bool {
        self.telemetry.iter().any(wanted)
    }
}

async fn spawn_node(me: PeerId) -> TestResult<Node> {
    Ok(node::start(me, "127.0.0.1:0".parse()?).await?)
}

fn manifest(seq: u64) -> ManifestHash {
    ManifestHash::new(vec![u8::try_from(seq % 256).expect("small"); 32]).expect("valid")
}

/// 接続 `settle` 本が認証済みか閉じるまで、owl の役を務める。
async fn serve(node: Node, me: PeerId, policy: Policy, settle: usize) -> Log {
    serve_keep(node, me, policy, settle).await.0
}

/// `serve` と同じだが、終わっても接続を閉じないよう Node を返す。
async fn serve_keep(node: Node, me: PeerId, policy: Policy, settle: usize) -> (Log, Node) {
    let (_running, stop) = watch::channel(false);
    serve_until_keep(node, me, policy, None, stop, move |log| {
        log.authenticated.len() + log.closed >= settle
    })
    .await
}

/// `until` が成り立つか `stop` が知らされるまで、owl の役を務める。
/// `announce` があれば、最初に認証が済んだときにその範囲の seq の Manifest を順に告知する。
async fn serve_until(
    node: Node,
    me: PeerId,
    policy: Policy,
    announce: Option<RangeInclusive<u64>>,
    stop: watch::Receiver<bool>,
    until: impl Fn(&Log) -> bool,
) -> Log {
    serve_until_keep(node, me, policy, announce, stop, until)
        .await
        .0
}

async fn serve_until_keep(
    mut node: Node,
    me: PeerId,
    policy: Policy,
    mut announce: Option<RangeInclusive<u64>>,
    mut stop: watch::Receiver<bool>,
    until: impl Fn(&Log) -> bool,
) -> (Log, Node) {
    let mut log = Log::default();
    let mut claimed: HashMap<ConnId, PeerId> = HashMap::new();
    while !until(&log) {
        let event = tokio::select! {
            event = node.events.recv() => event,
            Ok(()) = stop.changed() => None,
        };
        let Some(event) = event else {
            break;
        };
        let reply = match event {
            Event::AuthChallenge { conn, .. } if matches!(policy, Policy::Decline) => {
                Some(Command::Decline { conn })
            },
            Event::AuthChallenge { conn, exporter, role: _, claimed: peer } => {
                let bytes = exporter.as_bytes().to_vec();
                let signed_with = match &policy {
                    Policy::Replay(captured) => captured
                        .lock()
                        .expect("the captured proof lock")
                        .get_or_insert_with(|| bytes.clone())
                        .clone(),
                    Policy::Honest | Policy::RefuseAll | Policy::Decline => bytes.clone(),
                };
                let _known = log.exporters.insert(conn, bytes);
                let _named = claimed.insert(conn, peer);
                Some(Command::AuthProof {
                    conn,
                    proof: [signed_with, me.0.to_vec()].concat(),
                })
            },
            Event::PeerProof { conn, proof } => {
                let expected = log
                    .exporters
                    .get(&conn)
                    .zip(claimed.get(&conn))
                    .map(|(exporter, peer)| [exporter.clone(), peer.0.to_vec()].concat());
                let valid = expected.as_deref() == Some(&proof[..]);
                let accepted = valid && !matches!(policy, Policy::RefuseAll);
                Some(Command::PeerVerdict { conn, accepted })
            },
            Event::Authenticated { conn: _, peer } => {
                log.authenticated.push(peer);
                if let Some(seqs) = announce.take() {
                    // 知らせを読み続けられるよう、告知は別のタスクで送る
                    let commands = node.commands.clone();
                    drop(tokio::spawn(async move {
                        for seq in seqs {
                            let _sent = commands
                                .send(Command::Announce { seq, hash: manifest(seq) })
                                .await;
                        }
                    }));
                }
                None
            },
            Event::ManifestAnnounced { conn: _, origin, seq, hash } => {
                assert_eq!(hash, manifest(seq), "the hash travels unchanged");
                log.announced.push((origin, seq));
                None
            },
            Event::InventoryRequest { request } => {
                Some(Command::Inventory { request, ids: Vec::new() })
            },
            Event::ObjectRequest { request, id } => Some(Command::ObjectMissing { request, id }),
            Event::ManifestRequest { request } => {
                Some(Command::ManifestData { request, seq: 0, bytes: Vec::new() })
            },
            Event::PairPayload { .. }
            | Event::ReceivedObject { .. }
            | Event::ReceivedManifest { .. }
            | Event::EvidenceRequest { .. }
            | Event::EvidenceChunk { .. }
            | Event::EvidenceFailed { .. }
            | Event::LeaseAnnounced { .. } => None,
            Event::Closed { conn: _ } => {
                log.closed += 1;
                None
            },
            Event::Telemetry(telemetry) => {
                log.telemetry.push(telemetry);
                None
            },
        };
        if let Some(command) = reply {
            node.commands
                .send(command)
                .await
                .expect("the node is running");
        }
    }
    (log, node)
}

/// 2 つの端末を走らせ、両方が落ち着くまで待つ。
async fn both(a: (Node, PeerId, Policy, usize), b: (Node, PeerId, Policy, usize)) -> (Log, Log) {
    let a = tokio::spawn(serve(a.0, a.1, a.2, a.3));
    let b = tokio::spawn(serve(b.0, b.1, b.2, b.3));
    let logs = timeout(LIMIT, async { (a.await, b.await) })
        .await
        .expect("the peers settled");
    (logs.0.expect("a ran"), logs.1.expect("b ran"))
}

#[tokio::test]
async fn fr_syn_003_two_peers_authenticate_over_one_connection() -> TestResult {
    let alice = spawn_node(ALICE).await?;
    let bob = spawn_node(BOB).await?;
    alice
        .commands
        .send(Command::Connect(bob.addr))
        .await?;
    let (alice, bob) = both((alice, ALICE, Policy::Honest, 1), (bob, BOB, Policy::Honest, 1)).await;
    assert_eq!(alice.authenticated, [BOB]);
    assert_eq!(bob.authenticated, [ALICE]);
    let alice_exporters: Vec<_> = alice.exporters.values().collect();
    let bob_exporters: Vec<_> = bob.exporters.values().collect();
    assert_eq!(alice_exporters, bob_exporters, "both ends bind to the same connection");
    assert!(alice.saw(|t| matches!(t, Telemetry::Dialing { .. })));
    assert!(alice.saw(|t| matches!(t, Telemetry::Established { role: Role::Client, .. })));
    assert!(bob.saw(|t| matches!(t, Telemetry::Incoming { .. })));
    assert!(bob.saw(|t| matches!(t, Telemetry::Established { role: Role::Server, .. })));
    assert!(alice.saw(|t| *t == Telemetry::Authenticated { conn: ConnId(0), peer: BOB }));
    assert!(bob.saw(|t| matches!(t, Telemetry::Authenticated { peer: ALICE, .. })));
    Ok(())
}

#[tokio::test]
async fn telemetry_announces_where_the_node_listens() -> TestResult {
    let mut alice = spawn_node(ALICE).await?;
    let first = timeout(LIMIT, alice.events.recv()).await?;
    assert!(
        matches!(first, Some(Event::Telemetry(Telemetry::Listening { addr })) if addr == alice.addr),
        "{first:?}"
    );
    Ok(())
}

#[tokio::test]
async fn fr_mem_001_a_refused_peer_is_disconnected_without_authentication() -> TestResult {
    let alice = spawn_node(ALICE).await?;
    let bob = spawn_node(BOB).await?;
    alice
        .commands
        .send(Command::Connect(bob.addr))
        .await?;
    let (alice, bob) =
        both((alice, ALICE, Policy::Honest, 1), (bob, BOB, Policy::RefuseAll, 1)).await;
    assert_eq!((alice.authenticated.len(), bob.authenticated.len()), (0, 0));
    assert_eq!((alice.closed, bob.closed), (1, 1));
    assert!(
        bob.saw(|t| matches!(
            t,
            Telemetry::AuthRejected { reason: RejectReason::LocalRefused, .. }
        ))
    );
    assert!(alice.saw(|t| matches!(t, Telemetry::Closed { .. })));
    Ok(())
}

#[tokio::test]
async fn fr_syn_003_a_proof_replayed_on_another_connection_is_refused() -> TestResult {
    // 同じ端末からの重複接続は Full Mesh が防ぐため、証明を捕まえた攻撃者が
    // 別の端末から同じ Peer ID を名乗って再生する形で確かめる。
    let mallory = spawn_node(MALLORY).await?;
    let impostor = spawn_node(MALLORY).await?;
    let bob = spawn_node(BOB).await?;
    mallory
        .commands
        .send(Command::Connect(bob.addr))
        .await?;
    impostor
        .commands
        .send(Command::Connect(bob.addr))
        .await?;
    let captured = Arc::new(Mutex::new(None));
    let mallory =
        tokio::spawn(serve_keep(mallory, MALLORY, Policy::Replay(Arc::clone(&captured)), 1));
    let impostor = tokio::spawn(serve_keep(impostor, MALLORY, Policy::Replay(captured), 1));
    let bob = tokio::spawn(serve_keep(bob, BOB, Policy::Honest, 2));
    let (mallory, impostor, bob) =
        timeout(LIMIT, async { (mallory.await, impostor.await, bob.await) })
            .await
            .expect("the peers settled");
    let (mallory, _mallory_node) = mallory.expect("mallory ran");
    let (impostor, _impostor_node) = impostor.expect("impostor ran");
    let (bob, _bob_node) = bob.expect("bob ran");
    let exporters: Vec<_> = mallory
        .exporters
        .values()
        .chain(impostor.exporters.values())
        .collect();
    assert_eq!(exporters.len(), 2);
    assert_ne!(exporters[0], exporters[1], "each connection has its own binding");
    assert_eq!(bob.authenticated, [MALLORY], "only the connection the proof was made for");
    assert_eq!(bob.closed, 1);
    assert!(
        bob.saw(|t| matches!(
            t,
            Telemetry::AuthRejected { reason: RejectReason::LocalRefused, .. }
        ))
    );
    Ok(())
}

/// quiche だけで接続し、ハンドシェイクの後に各ストリームへ順に送る。`patience` の間に相手に閉じられたかを返す。
async fn raw_client(
    server: SocketAddr,
    writes: &[(u64, &[u8])],
    patience: Duration,
) -> TestResult<bool> {
    let socket = UdpSocket::bind("127.0.0.1:0").await?;
    let local = socket.local_addr()?;
    let mut scid = [0_u8; quiche::MAX_CONN_ID_LEN];
    boring::rand::rand_bytes(&mut scid)?;
    let scid = quiche::ConnectionId::from_ref(&scid);
    let mut conn = quiche::connect(None, &scid, local, server, &mut tls::client_config()?)?;
    let deadline = Instant::now() + patience;
    let mut sent = false;
    let mut buf = vec![0_u8; 65535];
    while Instant::now() < deadline {
        if conn.is_established() && !sent {
            for &(stream, bytes) in writes {
                let _written = conn.stream_send(stream, bytes, false)?;
            }
            sent = true;
        }
        loop {
            match conn.send(&mut buf) {
                Ok((len, info)) => {
                    let _sent = socket.send_to(&buf[..len], info.to).await?;
                },
                Err(quiche::Error::Done) => break,
                Err(e) => return Err(e.into()),
            }
        }
        if conn.is_closed() {
            return Ok(conn.peer_error().is_some());
        }
        let left = deadline.saturating_duration_since(Instant::now());
        let wait = conn
            .timeout()
            .unwrap_or(Duration::from_millis(50))
            .min(left);
        match timeout(wait, socket.recv_from(&mut buf)).await {
            Ok(received) => {
                let (len, from) = received?;
                let _read = conn.recv(&mut buf[..len], quiche::RecvInfo { from, to: local });
            },
            Err(_elapsed) => conn.on_timeout(),
        }
    }
    Ok(false)
}

#[tokio::test]
async fn nfr_sec_014_streams_other_than_authentication_stay_closed_until_authenticated()
-> TestResult {
    let bob = spawn_node(BOB).await?;
    let addr = bob.addr;
    let served = tokio::spawn(serve(bob, BOB, Policy::Honest, 1));
    let closed_by_peer = raw_client(addr, &[(4, b"sync before auth")], LIMIT).await?;
    let bob = timeout(LIMIT, served).await??;
    assert!(closed_by_peer, "the node closed the connection");
    assert!(bob.saw(|t| matches!(t, Telemetry::StreamRefused { stream: 4, .. })));
    assert_eq!(bob.exporters.len(), 0, "nothing reached owl");
    assert_eq!(bob.authenticated.len(), 0);
    Ok(())
}

#[tokio::test]
async fn nfr_sec_014_an_oversized_authentication_frame_closes_the_connection() -> TestResult {
    let bob = spawn_node(BOB).await?;
    let addr = bob.addr;
    let served = tokio::spawn(serve(bob, BOB, Policy::Honest, 1));
    let closed_by_peer = raw_client(addr, &[(0, &[0xff; 8])], LIMIT).await?;
    let bob = timeout(LIMIT, served).await??;
    assert!(closed_by_peer);
    assert!(bob.saw(|t| matches!(
        t,
        Telemetry::AuthRejected {
            reason: RejectReason::ProtocolViolation,
            ..
        }
    )));
    assert_eq!(bob.exporters.len(), 0);
    Ok(())
}

/// `wait` の間に届いたテレメトリを集める。
async fn telemetry_for(node: &mut Node, wait: Duration) -> Vec<Telemetry> {
    let mut seen = Vec::new();
    let deadline = Instant::now() + wait;
    while let Ok(Some(event)) = tokio::time::timeout_at(deadline, node.events.recv()).await {
        if let Event::Telemetry(telemetry) = event {
            seen.push(telemetry);
        }
    }
    seen
}

/// quiche のクライアントと、それが最初に送る Initial パケット（1200 バイトまで埋められている）。
async fn first_initial(server: SocketAddr) -> TestResult<(UdpSocket, quiche::Connection, Vec<u8>)> {
    let socket = UdpSocket::bind("127.0.0.1:0").await?;
    let local = socket.local_addr()?;
    let mut scid = [0_u8; quiche::MAX_CONN_ID_LEN];
    boring::rand::rand_bytes(&mut scid)?;
    let scid = quiche::ConnectionId::from_ref(&scid);
    let mut conn = quiche::connect(None, &scid, local, server, &mut tls::client_config()?)?;
    let mut buf = vec![0_u8; 1500];
    let (len, _info) = conn.send(&mut buf)?;
    buf.truncate(len);
    assert!(len >= 1200, "a client Initial is padded");
    Ok((socket, conn, buf))
}

/// `wait` の間に届いたデータグラム。
async fn answer(socket: &UdpSocket, wait: Duration) -> TestResult<Option<Vec<u8>>> {
    let mut buf = vec![0_u8; 65535];
    match timeout(wait, socket.recv_from(&mut buf)).await {
        Ok(received) => {
            let (len, _from) = received?;
            buf.truncate(len);
            Ok(Some(buf))
        },
        Err(_elapsed) => Ok(None),
    }
}

fn incoming(seen: &[Telemetry]) -> usize {
    seen.iter()
        .filter(|t| matches!(t, Telemetry::Incoming { .. }))
        .count()
}

#[tokio::test]
async fn rfc9000_a_short_initial_gets_no_answer_and_opens_no_connection() -> TestResult {
    let mut bob = spawn_node(BOB).await?;
    let (socket, _conn, initial) = first_initial(bob.addr).await?;
    let _sent = socket.send_to(&initial[..1199], bob.addr).await?;
    assert_eq!(answer(&socket, Duration::from_millis(300)).await?, None, "nothing to amplify");
    assert_eq!(incoming(&telemetry_for(&mut bob, Duration::from_millis(100)).await), 0);
    Ok(())
}

#[tokio::test]
async fn nfr_sec_014_an_initial_without_a_token_gets_a_retry_and_no_connection_state() -> TestResult
{
    let mut bob = spawn_node(BOB).await?;
    let (socket, _conn, initial) = first_initial(bob.addr).await?;
    for _ in 0..3 {
        let _sent = socket.send_to(&initial, bob.addr).await?;
        let mut reply = answer(&socket, Duration::from_secs(2))
            .await?
            .expect("an answer");
        let header = quiche::Header::from_slice(&mut reply, quiche::MAX_CONN_ID_LEN)?;
        assert_eq!(header.ty, quiche::Type::Retry);
        assert!(reply.len() < initial.len(), "a Retry is smaller than what provoked it");
    }
    assert_eq!(incoming(&telemetry_for(&mut bob, Duration::from_millis(300)).await), 0);
    Ok(())
}

/// Retry に答えたクライアントが送る、トークン付きの Initial。
async fn initial_with_token(server: SocketAddr) -> TestResult<(UdpSocket, Vec<u8>)> {
    let (socket, mut conn, initial) = first_initial(server).await?;
    let local = socket.local_addr()?;
    let _sent = socket.send_to(&initial, server).await?;
    let mut retry = answer(&socket, Duration::from_secs(2))
        .await?
        .expect("a Retry");
    let _read = conn.recv(&mut retry, quiche::RecvInfo { from: server, to: local })?;
    let mut buf = vec![0_u8; 1500];
    let (len, _info) = conn.send(&mut buf)?;
    buf.truncate(len);
    let header = quiche::Header::from_slice(&mut buf.clone(), quiche::MAX_CONN_ID_LEN)?;
    assert!(header.token.is_some_and(|t| !t.is_empty()), "the Initial carries the token");
    Ok((socket, buf))
}

#[tokio::test]
async fn nfr_sec_014_a_retry_token_opens_a_connection_only_from_the_address_it_was_sent_to()
-> TestResult {
    let mut bob = spawn_node(BOB).await?;
    let (socket, initial) = initial_with_token(bob.addr).await?;
    let elsewhere = UdpSocket::bind("127.0.0.1:0").await?;
    let _sent = elsewhere.send_to(&initial, bob.addr).await?;
    assert_eq!(
        incoming(&telemetry_for(&mut bob, Duration::from_millis(300)).await),
        0,
        "a token replayed from another address opens nothing"
    );
    let _sent = socket.send_to(&initial, bob.addr).await?;
    let _sent = socket.send_to(&initial, bob.addr).await?;
    assert_eq!(
        incoming(&telemetry_for(&mut bob, Duration::from_millis(300)).await),
        1,
        "the validated Initial opens one connection, and its retransmission reaches it"
    );
    Ok(())
}

/// 3 つの端末を走らせ、`done` が成り立つまで待つ。成り立ったら全員を止める。
async fn trio(
    nodes: [(Node, PeerId, Option<RangeInclusive<u64>>); 3],
    done: impl Fn(usize, &Log) -> bool + Send + Sync + Copy + 'static,
) -> Vec<Log> {
    let (stop, stopped) = watch::channel(false);
    let mut tasks = Vec::new();
    for (i, (node, me, announce)) in nodes.into_iter().enumerate() {
        tasks.push(tokio::spawn(serve_until(
            node,
            me,
            Policy::Honest,
            announce,
            stopped.clone(),
            move |log| done(i, log),
        )));
    }
    let first = timeout(LIMIT, tasks.remove(2))
        .await
        .expect("carol settled")
        .expect("ran");
    let _stopped = stop.send(true);
    let mut logs = Vec::new();
    for task in tasks {
        logs.push(
            timeout(LIMIT, task)
                .await
                .expect("stopped")
                .expect("ran"),
        );
    }
    logs.push(first);
    logs
}

#[tokio::test]
async fn fr_syn_004_an_announcement_reaches_a_peer_that_is_not_directly_connected() -> TestResult {
    let alice = spawn_node(ALICE).await?;
    let bob = spawn_node(BOB).await?;
    let carol = spawn_node(CAROL).await?;
    // alice — bob — carol（alice と carol は直接つながらない）
    bob.commands
        .send(Command::Connect(alice.addr))
        .await?;
    bob.commands
        .send(Command::Connect(carol.addr))
        .await?;
    let logs = trio(
        [(alice, ALICE, Some(7..=7)), (bob, BOB, None), (carol, CAROL, None)],
        |i, log| i == 2 && log.announced.contains(&(ALICE, 7)),
    )
    .await;
    assert_eq!(logs[2].authenticated, [BOB], "carol only knows bob");
    assert!(logs[1].announced.contains(&(ALICE, 7)), "bob heard it first");
    assert!(logs[2].saw(|t| matches!(t, Telemetry::GossipHeard { origin: ALICE, seq: 7, .. })));
    assert!(logs[0].saw(|t| matches!(t, Telemetry::Announced { seq: 7, .. })));
    Ok(())
}

#[tokio::test]
async fn a_peer_that_authenticates_later_catches_up() -> TestResult {
    let alice = spawn_node(ALICE).await?;
    let bob = spawn_node(BOB).await?;
    let carol = spawn_node(CAROL).await?;
    alice
        .commands
        .send(Command::Announce { seq: 3, hash: manifest(3) })
        .await?;
    alice
        .commands
        .send(Command::Connect(carol.addr))
        .await?;
    let logs = trio([(alice, ALICE, None), (bob, BOB, None), (carol, CAROL, None)], |i, log| {
        i == 2 && log.announced.contains(&(ALICE, 3))
    })
    .await;
    assert_eq!(logs[2].announced, [(ALICE, 3)], "told once, on authentication");
    assert_eq!(logs[1].announced, [], "bob is not connected to anyone");
    Ok(())
}

#[tokio::test]
async fn fr_mem_001_gossip_from_an_unauthenticated_peer_never_reaches_owl() -> TestResult {
    let bob = spawn_node(BOB).await?;
    let addr = bob.addr;
    let (stop, stopped) = watch::channel(false);
    let served = tokio::spawn(serve_until(bob, BOB, Policy::Honest, None, stopped, |_| false));
    let entry = hushway::gossip::GossipEntry { origin: ALICE, seq: 9, hash: manifest(9) };
    let framed = hushway::frame::encode(&entry.encode(), 128)?;
    // 名乗りだけして証明はしない端末が、告知を先に送る
    let hello = hushway::frame::encode(&hushway::auth::AuthFrame::Hello(ALICE).encode(), 128)?;
    let closed = raw_client(addr, &[(0, &hello), (2, &framed)], Duration::from_millis(800)).await?;
    let _stopped = stop.send(true);
    let bob = timeout(LIMIT, served).await??;
    assert!(!closed, "the gossip stream is held, not refused");
    assert_eq!(bob.announced, []);
    assert!(!bob.saw(|t| matches!(t, Telemetry::GossipHeard { .. })));
    assert_eq!(bob.exporters.len(), 1, "bob was asked to prove itself to the claimed peer");
    Ok(())
}

#[tokio::test]
async fn fr_syn_004_announcements_beyond_the_stream_window_wait_instead_of_closing_the_connection()
-> TestResult {
    // 1 件は 60 バイトほど。相手の窓（64 KiB）を超える量を一度に告知する
    const LAST: u64 = 1800;
    let alice = spawn_node(ALICE).await?;
    let bob = spawn_node(BOB).await?;
    alice
        .commands
        .send(Command::Connect(bob.addr))
        .await?;
    let (stop, stopped) = watch::channel(false);
    let alice = tokio::spawn(serve_until(
        alice,
        ALICE,
        Policy::Honest,
        Some(1..=LAST),
        stopped.clone(),
        |_| false,
    ));
    let bob = timeout(
        LIMIT,
        serve_until(bob, BOB, Policy::Honest, None, stopped, |log| {
            log.announced.contains(&(ALICE, LAST)) || log.closed > 0
        }),
    )
    .await?;
    let _stopped = stop.send(true);
    let alice = timeout(LIMIT, alice).await??;
    assert!(
        !alice.saw(|t| matches!(t, Telemetry::StreamBlocked { .. })),
        "a full window is not a reason to close"
    );
    assert_eq!(bob.closed, 0);
    assert_eq!(bob.announced.last(), Some(&(ALICE, LAST)), "the last one arrives");
    let seqs: Vec<u64> = bob
        .announced
        .iter()
        .map(|&(_, seq)| seq)
        .collect();
    assert!(seqs.is_sorted(), "in order");
    Ok(())
}

#[tokio::test]
async fn fr_syn_003_an_unregistered_device_declines_and_nobody_is_authenticated() -> TestResult {
    let alice = spawn_node(ALICE).await?;
    let bob = spawn_node(BOB).await?;
    alice
        .commands
        .send(Command::Connect(bob.addr))
        .await?;
    let (alice, bob) =
        both((alice, ALICE, Policy::Decline, 1), (bob, BOB, Policy::Honest, 1)).await;
    assert!(
        alice.saw(|t| matches!(
            t,
            Telemetry::AuthRejected { reason: RejectReason::LocalDeclined, .. }
        ))
    );
    assert_eq!(alice.authenticated.len() + bob.authenticated.len(), 0);
    assert_eq!(bob.closed, 1, "the peer sees the connection closed");
    Ok(())
}
