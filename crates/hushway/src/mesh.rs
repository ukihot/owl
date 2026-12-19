//! Full Mesh の接続計画（Phase 12 T12-01、設計書 9.10・14 章）。
//!
//! 10 台規模の端末が全員と直接つながるための、純粋な判断だけを持つ。
//! 発見（mDNS）したアドレスと既存の接続を受け取り、
//! 「どこへ新しく接続するか」「どの重複を閉じるか」を返す。
//! 実際の QUIC の接続・認証・同期は [`crate::node`] と owl が担い、
//! ここでは相手が構成員かどうかを判断しない（認証で確かめる）。
//!
//! 重複の解消は決定的にする：認証済みの同じ相手への接続が複数あれば、
//! Peer ID の小さい側が接続した（Client）接続を残す。両端が同じ規則で
//! 同じ接続を選ぶので、互いに相手の接続を閉じ合って全て切れることはない。

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::net::SocketAddr;
use std::time::Duration;

use crate::auth::{PeerId, Role};

/// 発見したアドレスを覚えておく長さ。広告の TTL（120 秒）より少し長く取る。
pub const DISCOVERY_TTL: Duration = Duration::from_secs(150);
/// 接続に失敗した後の待ちの初め。失敗のたびに倍になり、[`BACKOFF_MAX`] で止まる。
pub const BACKOFF_BASE: Duration = Duration::from_secs(30);
/// 接続に失敗した後の待ちの上限。
pub const BACKOFF_MAX: Duration = Duration::from_secs(300);

/// 既にある接続（計画の入力）。`addr` は相手のアドレス
/// （自分が接続した側では相手の待ち受けアドレス、受けた側では相手の送信元）。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Existing {
    /// 接続の番号（閉じるときに指す）
    pub conn: u64,
    /// 相手のアドレス
    pub addr: SocketAddr,
    /// 自分の役割
    pub role: Role,
    /// 相手が名乗った Peer ID（認証前は名乗りだけ）
    pub peer: Option<PeerId>,
    /// 認証が済んでいるか
    pub authenticated: bool,
}

/// 計画の結果。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MeshAction {
    /// このアドレスへ新しく接続する
    Dial(SocketAddr),
    /// この接続を閉じる（重複・自分自身への接続）
    Close(u64),
}

#[derive(Debug, Clone, Copy)]
struct Known {
    seen: Duration,
    attempt: Option<Duration>,
    failures: u32,
}

/// 発見した相手と接続の失敗を覚え、接続計画を作る。
#[derive(Debug, Default)]
pub struct MeshPlanner {
    known: BTreeMap<SocketAddr, Known>,
    /// 待ち受けアドレスと、そこで認証できた相手の対応。
    /// 相手から受けた接続でつながっている間、そのアドレスへ張り直さないために覚える。
    covered: BTreeMap<SocketAddr, PeerId>,
}

impl MeshPlanner {
    /// 空の計画器を作る。
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// 発見したアドレスを覚える。同じアドレスを何度見ても一つにまとめる。
    pub fn observe(&mut self, addr: SocketAddr, now: Duration) {
        let entry =
            self.known
                .entry(addr)
                .or_insert(Known { seen: now, attempt: None, failures: 0 });
        entry.seen = now;
    }

    /// 接続を試みたことを記録する（失敗の待ちの起点）。
    pub fn attempted(&mut self, addr: SocketAddr, now: Duration) {
        if let Some(entry) = self.known.get_mut(&addr) {
            entry.attempt = Some(now);
        }
    }

    /// 接続が認証に至らず終わったことを記録する。次に張るまでの待ちが伸びる。
    pub fn failed(&mut self, addr: SocketAddr, now: Duration) {
        if let Some(entry) = self.known.get_mut(&addr) {
            entry.failures = entry.failures.saturating_add(1).min(16);
            if entry.attempt.is_none() {
                entry.attempt = Some(now);
            }
        }
    }

    /// 接続が認証まで進んだことを記録する。失敗の記録を消す。
    pub fn succeeded(&mut self, addr: SocketAddr) {
        if let Some(entry) = self.known.get_mut(&addr) {
            entry.failures = 0;
            entry.attempt = None;
        }
    }

    /// 接続計画を作る。`now` は単調な経過時間、`capacity` は同時に持てる接続の上限。
    ///
    /// - 発見した相手のうち、既存の接続がなく、失敗の待ちが明けているものへ接続する。
    /// - 自分自身・未指定アドレス（0.0.0.0 等）・ポート 0 へは接続しない
    ///   （未指定アドレスへの接続は意図しない相手につながりうる）。
    /// - 認証済みの同じ相手への重複と、自分自身への接続は閉じる。
    /// - 容量を超えては張らない。張る順序はアドレス順で決定的。
    pub fn plan(
        &mut self,
        local_addr: SocketAddr,
        local_peer: PeerId,
        existing: &[Existing],
        capacity: usize,
        now: Duration,
    ) -> Vec<MeshAction> {
        self.known
            .retain(|_, known| now.saturating_sub(known.seen) <= DISCOVERY_TTL);
        // 自分が接続して認証できた相手は、待ち受けアドレスと対応付けて覚える。
        for conn in existing
            .iter()
            .filter(|conn| conn.authenticated && conn.role == Role::Client)
        {
            if let Some(peer) = conn.peer {
                let _previous = self.covered.insert(conn.addr, peer);
            }
        }
        let mut actions = Vec::new();
        let closing = duplicates_to_close(local_peer, existing);
        actions.extend(
            closing
                .iter()
                .map(|conn| MeshAction::Close(*conn)),
        );

        let kept: Vec<&Existing> = existing
            .iter()
            .filter(|conn| !closing.contains(&conn.conn))
            .collect();
        let connected: BTreeSet<SocketAddr> = kept.iter().map(|conn| conn.addr).collect();
        let authenticated_peers: BTreeSet<[u8; 16]> = kept
            .iter()
            .filter(|conn| conn.authenticated)
            .filter_map(|conn| conn.peer)
            .map(|peer| peer.0)
            .collect();
        let mut room = capacity.saturating_sub(kept.len());
        for (addr, known) in &self.known {
            if room == 0 {
                break;
            }
            if *addr == local_addr
                || addr.ip().is_unspecified()
                || addr.port() == 0
                || connected.contains(addr)
                || self
                    .covered
                    .get(addr)
                    .is_some_and(|peer| authenticated_peers.contains(&peer.0))
                || !backoff_elapsed(known, now)
            {
                continue;
            }
            actions.push(MeshAction::Dial(*addr));
            room -= 1;
        }
        actions
    }
}

fn backoff_elapsed(known: &Known, now: Duration) -> bool {
    if known.failures == 0 {
        return true;
    }
    let Some(attempt) = known.attempt else {
        return true;
    };
    let shift = known.failures.saturating_sub(1).min(4);
    let wait = (BACKOFF_BASE * (1_u32 << shift)).min(BACKOFF_MAX);
    now.saturating_sub(attempt) >= wait
}

/// 閉じるべき重複の接続番号（決定的）。
fn duplicates_to_close(local_peer: PeerId, existing: &[Existing]) -> BTreeSet<u64> {
    let mut closing = BTreeSet::new();
    // 認証済みの同じ相手への接続は一つだけ残す。自分自身への接続はすべて閉じる。
    let mut by_peer: HashMap<PeerId, Vec<&Existing>> = HashMap::new();
    for conn in existing.iter().filter(|conn| conn.authenticated) {
        if let Some(peer) = conn.peer {
            by_peer.entry(peer).or_default().push(conn);
        }
    }
    for (peer, conns) in by_peer {
        if peer == local_peer {
            closing.extend(conns.iter().map(|conn| conn.conn));
            continue;
        }
        if conns.len() < 2 {
            continue;
        }
        // Peer ID の小さい側が接続した接続を残す。両端で同じ選択になる。
        let preferred = if local_peer.0 < peer.0 {
            Role::Client
        } else {
            Role::Server
        };
        let keep = conns
            .iter()
            .filter(|conn| conn.role == preferred)
            .min_by_key(|conn| conn.conn)
            .or_else(|| conns.iter().min_by_key(|conn| conn.conn));
        if let Some(keep) = keep {
            closing.extend(
                conns
                    .iter()
                    .filter(|conn| conn.conn != keep.conn)
                    .map(|conn| conn.conn),
            );
        }
    }
    // 認証前の、同じアドレスへの自分の接続の重複は古い方だけ残す。
    let mut dialed: HashMap<SocketAddr, u64> = HashMap::new();
    for conn in existing
        .iter()
        .filter(|conn| conn.role == Role::Client)
    {
        match dialed.get(&conn.addr) {
            None => {
                let _previous = dialed.insert(conn.addr, conn.conn);
            },
            Some(kept) => {
                let _inserted = closing.insert((*kept).max(conn.conn));
                let _previous = dialed.insert(conn.addr, (*kept).min(conn.conn));
            },
        }
    }
    closing
}
