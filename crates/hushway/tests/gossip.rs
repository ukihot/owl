//! Gossip（設計書 9.11.2）：`{ Peer ID, seq, Manifest の ObjectHash }` の通知と、その受入・中継の判断。
//!
//! Gossip は同期のきっかけにすぎず、正しさの根拠にしない（FR-SYN-004）。中身は owl が Manifest で確かめる。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use std::collections::VecDeque;

use hushway::auth::PeerId;
use hushway::gossip::{GossipEntry, GossipError, Heard, MAX_HASH, ManifestHash, Rumors};
use proptest::prelude::*;

const ALICE: PeerId = PeerId([0xa1; 16]);
const BOB: PeerId = PeerId([0xb0; 16]);
const CAROL: PeerId = PeerId([0xc0; 16]);

fn hash(byte: u8) -> ManifestHash {
    ManifestHash::new(vec![byte; 32]).expect("32 bytes is a valid hash")
}

fn entry(origin: PeerId, seq: u64, byte: u8) -> GossipEntry {
    GossipEntry { origin, seq, hash: hash(byte) }
}

#[test]
fn a_manifest_hash_is_between_one_and_the_maximum_bytes() {
    assert!(ManifestHash::new(Vec::new()).is_none());
    assert!(ManifestHash::new(vec![0; 1]).is_some());
    assert!(ManifestHash::new(vec![0; MAX_HASH]).is_some());
    assert!(ManifestHash::new(vec![0; MAX_HASH + 1]).is_none());
}

proptest! {
    #[test]
    fn entries_round_trip(
        origin in any::<[u8; 16]>(),
        seq in any::<u64>(),
        bytes in prop::collection::vec(any::<u8>(), 1..=MAX_HASH),
    ) {
        let original = GossipEntry {
            origin: PeerId(origin),
            seq,
            hash: ManifestHash::new(bytes).expect("in range"),
        };
        prop_assert_eq!(GossipEntry::decode(&original.encode())?, original);
    }
}

#[test]
fn nfr_sec_014_malformed_entries_are_refused() {
    let valid = entry(ALICE, 7, 1).encode();
    let mut wrong_tag = valid.clone();
    wrong_tag[0] = 9;
    let without_hash = valid[..1 + 16 + 8].to_vec();
    let oversized = [&valid[..1 + 16 + 8], &[0; MAX_HASH + 1][..]].concat();
    for bytes in [&[][..], &[1][..], &valid[..10], &wrong_tag, &without_hash, &oversized] {
        assert_eq!(GossipEntry::decode(bytes), Err(GossipError::Malformed), "{bytes:?}");
    }
}

#[test]
fn announcing_records_our_own_entry() {
    let mut rumors = Rumors::new(ALICE);
    assert_eq!(rumors.announce(3, hash(1)), entry(ALICE, 3, 1));
    assert_eq!(rumors.known(), [entry(ALICE, 3, 1)]);
}

#[test]
fn news_is_notified_and_relayed_once() {
    let mut rumors = Rumors::new(BOB);
    assert_eq!(rumors.hear(ALICE, entry(ALICE, 1, 1)), Heard::NotifyAndRelay);
    assert_eq!(rumors.hear(ALICE, entry(ALICE, 1, 1)), Heard::Ignored, "no flooding");
    assert_eq!(rumors.hear(CAROL, entry(ALICE, 1, 1)), Heard::Ignored);
    assert_eq!(rumors.hear(CAROL, entry(ALICE, 2, 2)), Heard::NotifyAndRelay);
    assert_eq!(rumors.known(), [entry(ALICE, 2, 2)]);
}

#[test]
fn an_older_relayed_entry_is_ignored() {
    let mut rumors = Rumors::new(BOB);
    let _heard = rumors.hear(ALICE, entry(ALICE, 5, 5));
    assert_eq!(rumors.hear(CAROL, entry(ALICE, 4, 4)), Heard::Ignored);
    assert_eq!(rumors.known(), [entry(ALICE, 5, 5)]);
}

#[test]
fn nobody_speaks_for_us() {
    let mut rumors = Rumors::new(ALICE);
    let _ours = rumors.announce(1, hash(1));
    assert_eq!(rumors.hear(BOB, entry(ALICE, 99, 9)), Heard::Ignored);
    assert_eq!(rumors.known(), [entry(ALICE, 1, 1)]);
}

#[test]
fn the_origin_itself_overrides_an_inflated_relay() {
    let mut rumors = Rumors::new(BOB);
    assert_eq!(rumors.hear(CAROL, entry(ALICE, u64::MAX, 6)), Heard::NotifyAndRelay);
    assert_eq!(
        rumors.hear(ALICE, entry(ALICE, 3, 3)),
        Heard::NotifyAndRelay,
        "a relay cannot silence the origin"
    );
    assert_eq!(rumors.known(), [entry(ALICE, 3, 3)]);
}

#[test]
fn conflicting_hashes_for_one_seq_reach_owl_but_are_not_spread() {
    let mut rumors = Rumors::new(BOB);
    let _heard = rumors.hear(CAROL, entry(ALICE, 4, 4));
    assert_eq!(rumors.hear(CAROL, entry(ALICE, 4, 8)), Heard::Notify);
    assert_eq!(rumors.known(), [entry(ALICE, 4, 4)], "the first stays");
}

#[test]
fn known_entries_are_listed_in_a_stable_order() {
    let mut rumors = Rumors::new(BOB);
    let _c = rumors.hear(CAROL, entry(CAROL, 1, 1));
    let _a = rumors.hear(ALICE, entry(ALICE, 1, 1));
    let _b = rumors.announce(1, hash(1));
    assert_eq!(rumors.known(), [entry(ALICE, 1, 1), entry(BOB, 1, 1), entry(CAROL, 1, 1)]);
}

/// 一列につないだ端末（隣とだけ接続）で、各端末の告知が順不同の配送を経て全員に届くか。
/// 接続ごとの配送は QUIC のストリームと同じく順序を保つ。
fn spread(nodes: usize, announcements: &[(usize, u64)], choices: &[usize]) -> Vec<Rumors> {
    let ids: Vec<PeerId> = (0..nodes)
        .map(|i| PeerId([u8::try_from(i + 1).expect("few"); 16]))
        .collect();
    let mut rumors: Vec<Rumors> = ids.iter().map(|&id| Rumors::new(id)).collect();
    // links[(from, to)]：from から to へ送ったまだ届いていない告知
    let mut links: Vec<((usize, usize), VecDeque<GossipEntry>)> = Vec::new();
    for i in 0..nodes.saturating_sub(1) {
        links.push(((i, i + 1), VecDeque::new()));
        links.push(((i + 1, i), VecDeque::new()));
    }
    let send = |links: &mut Vec<((usize, usize), VecDeque<GossipEntry>)>,
                from: usize,
                except: Option<usize>,
                e: &GossipEntry| {
        for ((a, b), queue) in links.iter_mut() {
            if *a == from && Some(*b) != except {
                queue.push_back(e.clone());
            }
        }
    };
    let mut pending: VecDeque<(usize, u64)> = announcements.iter().copied().collect();
    let mut choice = choices.iter().copied().cycle();
    for _ in 0..10_000 {
        let busy: Vec<usize> = links
            .iter()
            .enumerate()
            .filter(|(_, (_, q))| !q.is_empty())
            .map(|(i, _)| i)
            .collect();
        let pick = choice.next().unwrap_or(0);
        if !pending.is_empty() && (busy.is_empty() || pick % 3 == 0) {
            let (node, seq) = pending.pop_front().expect("pending");
            let announced =
                rumors[node].announce(seq, hash(u8::try_from(seq % 251).expect("small")));
            send(&mut links, node, None, &announced);
            continue;
        }
        let Some(&link) = busy.get(pick % busy.len().max(1)) else {
            return rumors;
        };
        let ((from, to), queue) = &mut links[link];
        let (from, to) = (*from, *to);
        let delivered = queue.pop_front().expect("busy");
        if rumors[to].hear(ids[from], delivered.clone()) == Heard::NotifyAndRelay {
            send(&mut links, to, Some(from), &delivered);
        }
    }
    panic!("gossip did not settle");
}

proptest! {
    #[test]
    fn fr_syn_004_the_latest_announcement_of_every_peer_reaches_everyone(
        nodes in 2_usize..6,
        raw in prop::collection::vec((any::<usize>(), 1_u64..1000), 1..12),
        choices in prop::collection::vec(any::<usize>(), 1..64),
    ) {
        // 各端末の告知は seq が増える順に行う
        let mut last = vec![0_u64; nodes];
        let announcements: Vec<(usize, u64)> = raw
            .iter()
            .map(|&(node, step)| {
                let node = node % nodes;
                last[node] += step;
                (node, last[node])
            })
            .collect();
        let rumors = spread(nodes, &announcements, &choices);
        let expected: Vec<(u64, PeerId)> = (0..nodes)
            .filter(|&i| last[i] > 0)
            .map(|i| (last[i], PeerId([u8::try_from(i + 1).expect("few"); 16])))
            .collect();
        prop_assert!(!expected.is_empty());
        for r in &rumors {
            let known: Vec<(u64, PeerId)> = r.known().into_iter().map(|e| (e.seq, e.origin)).collect();
            let mut want = expected.clone();
            want.sort_by_key(|(_, id)| id.0);
            prop_assert_eq!(known, want);
        }
    }
}

#[test]
fn t12_02_lease_announcements_round_trip_and_are_deduplicated() {
    use hushway::gossip::{GossipFrame, MAX_LEASE_ANNOUNCEMENT};

    let announcement = vec![0x5a_u8; 200];
    let frame = GossipFrame::Lease(announcement.clone());
    assert_eq!(GossipFrame::decode(&frame.encode()), Ok(frame));
    // 上限を超える告知・空の告知・未知の種類は読めない（owl に渡さない）。
    assert!(
        GossipFrame::decode(&GossipFrame::Lease(vec![1; MAX_LEASE_ANNOUNCEMENT + 1]).encode())
            .is_err()
    );
    assert!(GossipFrame::decode(&[2]).is_err());
    assert!(GossipFrame::decode(&[9, 1, 2, 3]).is_err());

    let mut rumors = Rumors::new(ALICE);
    assert!(rumors.hear_lease(announcement.clone()), "first time relays");
    assert!(!rumors.hear_lease(announcement.clone()), "duplicate does not relay");
    assert_eq!(rumors.known_leases(), vec![announcement]);
    // 自分の告知も覚え、新しく認証した端末へ渡せる。
    let own = vec![0x11_u8; 64];
    rumors.announce_lease(own.clone());
    assert!(rumors.known_leases().contains(&own));
    assert!(!rumors.hear_lease(own), "own lease coming back is a duplicate");
}
