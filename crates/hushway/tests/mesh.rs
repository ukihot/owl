//! Full Mesh の接続計画（Phase 12 T12-01、設計書 9.10・14 章）。
//!
//! 実 QUIC・実 mDNS は使わず、発見したアドレスと既存の接続から
//! 「どこへ接続し、どの重複を閉じるか」だけを純粋に確かめる。

use std::collections::BTreeSet;
use std::net::SocketAddr;
use std::time::Duration;

use hushway::auth::{PeerId, Role};
use hushway::mesh::{Existing, MeshAction, MeshPlanner};

fn addr(last: u8) -> SocketAddr {
    SocketAddr::from(([10, 0, 0, last], 4433))
}

const fn peer(last: u8) -> PeerId {
    let mut id = [0_u8; 16];
    if let Some(slot) = id.last_mut() {
        *slot = last;
    }
    PeerId(id)
}

const fn secs(n: u64) -> Duration {
    Duration::from_secs(n)
}

fn dials(actions: &[MeshAction]) -> Vec<SocketAddr> {
    actions
        .iter()
        .filter_map(|action| match action {
            MeshAction::Dial(to) => Some(*to),
            MeshAction::Close(_) => None,
        })
        .collect()
}

fn closes(actions: &[MeshAction]) -> Vec<u64> {
    actions
        .iter()
        .filter_map(|action| match action {
            MeshAction::Close(conn) => Some(*conn),
            MeshAction::Dial(_) => None,
        })
        .collect()
}

#[test]
fn t12_01_discovered_peers_are_dialed_once_each() {
    let mut planner = MeshPlanner::new();
    planner.observe(addr(2), secs(0));
    planner.observe(addr(2), secs(1));
    planner.observe(addr(3), secs(1));
    let actions = planner.plan(addr(1), peer(1), &[], 64, secs(1));
    assert_eq!(dials(&actions), vec![addr(2), addr(3)]);
    assert_eq!(closes(&actions).len(), 0);
}

#[test]
fn t12_01_self_unspecified_and_port_zero_are_never_dialed() {
    let mut planner = MeshPlanner::new();
    planner.observe(addr(1), secs(0));
    planner.observe(SocketAddr::from(([0, 0, 0, 0], 4433)), secs(0));
    planner.observe(SocketAddr::from(([10, 0, 0, 9], 0)), secs(0));
    let actions = planner.plan(addr(1), peer(1), &[], 64, secs(0));
    assert_eq!(actions.len(), 0, "{actions:?}");
}

#[test]
fn t12_01_existing_connection_suppresses_a_second_dial() {
    let mut planner = MeshPlanner::new();
    planner.observe(addr(2), secs(0));
    planner.observe(addr(3), secs(0));
    let existing = [Existing {
        conn: 7,
        addr: addr(2),
        role: Role::Client,
        peer: None,
        authenticated: false,
    }];
    let actions = planner.plan(addr(1), peer(1), &existing, 64, secs(0));
    assert_eq!(dials(&actions), vec![addr(3)]);
}

#[test]
fn t12_01_capacity_is_respected_in_address_order() {
    let mut planner = MeshPlanner::new();
    for last in [5_u8, 3, 4, 2] {
        planner.observe(addr(last), secs(0));
    }
    // 既存 1 本 + 容量 3 なので、新しく張れるのは 2 本まで。順序はアドレス順で決定的。
    let existing = [Existing {
        conn: 1,
        addr: addr(9),
        role: Role::Server,
        peer: Some(peer(9)),
        authenticated: true,
    }];
    let actions = planner.plan(addr(1), peer(1), &existing, 3, secs(0));
    assert_eq!(dials(&actions), vec![addr(2), addr(3)]);
}

#[test]
fn t12_01_stale_discovery_expires_but_fresh_one_is_kept() {
    let mut planner = MeshPlanner::new();
    planner.observe(addr(2), secs(0));
    planner.observe(addr(3), secs(100));
    // 広告の TTL（120 秒）を超えて見ていない相手は、もう接続先にしない。
    let actions = planner.plan(addr(1), peer(1), &[], 64, secs(200));
    assert_eq!(dials(&actions), vec![addr(3)]);
}

#[test]
fn t12_01_failed_dials_back_off_and_success_resets() {
    let mut planner = MeshPlanner::new();
    planner.observe(addr(2), secs(0));
    planner.attempted(addr(2), secs(0));
    planner.failed(addr(2), secs(1));
    // 失敗直後は張り直さない（広告が来続けても接続の嵐にしない）。
    assert_eq!(dials(&planner.plan(addr(1), peer(1), &[], 64, secs(10))).len(), 0);
    planner.observe(addr(2), secs(40));
    assert_eq!(dials(&planner.plan(addr(1), peer(1), &[], 64, secs(40))), vec![addr(2)]);
    // 二度目の失敗では待ちが伸びる。
    planner.attempted(addr(2), secs(40));
    planner.failed(addr(2), secs(41));
    planner.observe(addr(2), secs(90));
    assert_eq!(dials(&planner.plan(addr(1), peer(1), &[], 64, secs(90))).len(), 0);
    // 成功すれば失敗の記録は消え、切れたらすぐ張り直せる。
    planner.succeeded(addr(2));
    planner.observe(addr(2), secs(95));
    assert_eq!(dials(&planner.plan(addr(1), peer(1), &[], 64, secs(95))), vec![addr(2)]);
}

#[test]
fn t12_01_duplicate_authenticated_peer_keeps_the_deterministic_side() {
    // 自分（1）< 相手（2）：自分が接続した側（Client）を残し、受けた側を閉じる。
    // 相手から見ても同じ接続が残るので、両側で食い違わない。
    let mut planner = MeshPlanner::new();
    let existing = [
        Existing {
            conn: 10,
            addr: addr(2),
            role: Role::Client,
            peer: Some(peer(2)),
            authenticated: true,
        },
        Existing {
            conn: 11,
            addr: SocketAddr::from(([10, 0, 0, 2], 51000)),
            role: Role::Server,
            peer: Some(peer(2)),
            authenticated: true,
        },
    ];
    let actions = planner.plan(addr(1), peer(1), &existing, 64, secs(0));
    assert_eq!(closes(&actions), vec![11]);

    // 自分（2）> 相手（1）：受けた側（Server）を残す。
    let existing = [
        Existing {
            conn: 20,
            addr: addr(1),
            role: Role::Client,
            peer: Some(peer(1)),
            authenticated: true,
        },
        Existing {
            conn: 21,
            addr: SocketAddr::from(([10, 0, 0, 1], 51000)),
            role: Role::Server,
            peer: Some(peer(1)),
            authenticated: true,
        },
    ];
    let actions = planner.plan(addr(2), peer(2), &existing, 64, secs(0));
    assert_eq!(closes(&actions), vec![20]);
}

#[test]
fn t12_01_a_connection_to_oneself_is_closed() {
    let mut planner = MeshPlanner::new();
    let existing = [Existing {
        conn: 3,
        addr: addr(1),
        role: Role::Client,
        peer: Some(peer(1)),
        authenticated: true,
    }];
    let actions = planner.plan(addr(1), peer(1), &existing, 64, secs(0));
    assert_eq!(closes(&actions), vec![3]);
}

#[test]
fn t12_01_duplicate_unauthenticated_dials_to_one_address_are_pruned() {
    let mut planner = MeshPlanner::new();
    let existing = [
        Existing {
            conn: 5,
            addr: addr(2),
            role: Role::Client,
            peer: None,
            authenticated: false,
        },
        Existing {
            conn: 6,
            addr: addr(2),
            role: Role::Client,
            peer: None,
            authenticated: false,
        },
    ];
    let actions = planner.plan(addr(1), peer(1), &existing, 64, secs(0));
    assert_eq!(closes(&actions), vec![6]);
    assert_eq!(dials(&actions).len(), 0);
}

#[test]
fn t12_01_ten_peers_form_a_full_mesh_of_45_connections() {
    // 10 台全員が全員を発見して接続し合い、重複を閉じると 45 本（= 10*9/2）になる。
    let mut kept_directed = 0_usize;
    for me in 1..=10_u8 {
        let mut planner = MeshPlanner::new();
        for other in 1..=10_u8 {
            if other != me {
                planner.observe(addr(other), secs(0));
            }
        }
        let first = planner.plan(addr(me), peer(me), &[], 64, secs(0));
        assert_eq!(dials(&first).len(), 9, "peer {me} dials every other peer");

        // 全員が接続し合った直後：自分からの 9 本と、相手からの 9 本が認証済みで並ぶ。
        let mut existing = Vec::new();
        let mut conn = 0_u64;
        for other in 1..=10_u8 {
            if other == me {
                continue;
            }
            conn += 1;
            existing.push(Existing {
                conn,
                addr: addr(other),
                role: Role::Client,
                peer: Some(peer(other)),
                authenticated: true,
            });
            conn += 1;
            existing.push(Existing {
                conn,
                addr: SocketAddr::from(([10, 0, 0, other], 51000)),
                role: Role::Server,
                peer: Some(peer(other)),
                authenticated: true,
            });
        }
        let actions = planner.plan(addr(me), peer(me), &existing, 64, secs(1));
        assert_eq!(closes(&actions).len(), 9, "peer {me} prunes duplicates");
        assert!(dials(&actions).is_empty(), "peer {me} needs no new dial");
        kept_directed += existing.len() - closes(&actions).len();
    }
    // 各接続は両端で 1 本ずつ数えるので、 kept は 45 本 × 2。
    assert_eq!(kept_directed, 90);
}

#[test]
fn t12_01_plan_never_dials_self_existing_or_beyond_capacity() {
    // 決定的な疑似乱数で入力を散らし、不変条件だけを確かめる。
    let mut seed = 0x2545_u64;
    let mut next = move || {
        seed = seed
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        u32::try_from(seed >> 33).unwrap_or(0)
    };
    for _round in 0..200 {
        let mut planner = MeshPlanner::new();
        let mut discovered = BTreeSet::new();
        for _ in 0..(next() % 12) {
            let last = u8::try_from(next() % 12 + 1).unwrap_or(1);
            planner.observe(addr(last), secs(0));
            let _inserted = discovered.insert(addr(last));
        }
        let mut existing = Vec::new();
        for conn in 0..u64::from(next() % 6) {
            let last = u8::try_from(next() % 12 + 1).unwrap_or(1);
            existing.push(Existing {
                conn,
                addr: addr(last),
                role: Role::Client,
                peer: None,
                authenticated: false,
            });
        }
        let capacity = usize::try_from(next() % 8).unwrap_or(0);
        let actions = planner.plan(addr(1), peer(1), &existing, capacity, secs(0));
        let planned_dials = dials(&actions);
        let unique: BTreeSet<_> = planned_dials.iter().collect();
        assert_eq!(unique.len(), planned_dials.len(), "no duplicate dials");
        for to in &planned_dials {
            assert_ne!(*to, addr(1), "never dial self");
            assert!(discovered.contains(to), "only dial discovered peers");
            assert!(!existing.iter().any(|c| c.addr == *to), "never dial an existing connection");
        }
        let closing = closes(&actions).len();
        assert!(
            existing.len() - closing + planned_dials.len()
                <= capacity.max(existing.len() - closing),
            "capacity respected"
        );
    }
}
