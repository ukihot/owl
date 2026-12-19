//! Anti-Entropy の照合（設計書 9.11.3、P-18 の Rust 側）。
//!
//! 実 QUIC・実 LAN は VM の UDP 制約で検証できないので、ここでは照合の
//! 純粋な部分（範囲の分割・digest・欠落の計算・フレームの符号化）だけを
//! 性質テストで検証する。接続越しの同期は未検証として分離する。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use std::collections::BTreeSet;

use hushway::sync::{IdRange, ObjectId, SyncFrame, missing, object_hash, range_digest, range_ids};
use proptest::prelude::*;

fn id_set() -> impl Strategy<Value = BTreeSet<ObjectId>> {
    prop::collection::vec(any::<[u8; 16]>(), 0..64).prop_map(|ids| ids.into_iter().collect())
}

proptest! {
    /// 範囲を割っても、左右の件数の和は全体と一致し、ID はどちらか一方にだけ入る。
    #[test]
    fn p18_split_partitions_the_range(ids in id_set()) {
        let (left, right) = IdRange::all().split().expect("all range splits");
        let (left_count, _) = range_digest(&ids, left);
        let (right_count, _) = range_digest(&ids, right);
        prop_assert_eq!(left_count + right_count, u64::try_from(ids.len()).expect("count fits"));
        for id in &ids {
            prop_assert!(left.contains(id) ^ right.contains(id));
        }
        // 葉の列挙は digest の件数と一致する
        prop_assert_eq!(u64::try_from(range_ids(&ids, left).len()).expect("count fits"), left_count);
        prop_assert_eq!(u64::try_from(range_ids(&ids, right).len()).expect("count fits"), right_count);
    }

    /// 同じ集合なら、挿入の順序と重複によらず digest は同じ（再送・重複に強い）。
    #[test]
    fn p18_digest_ignores_order_and_duplicates(
        raw in prop::collection::vec(any::<[u8; 16]>(), 0..64),
        extra in prop::collection::vec(any::<[u8; 16]>(), 0..16),
    ) {
        let forward: BTreeSet<_> = raw.iter().copied().collect();
        let backward: BTreeSet<_> = raw.iter().rev().copied().chain(raw.iter().copied()).collect();
        prop_assert_eq!(
            range_digest(&forward, IdRange::all()),
            range_digest(&backward, IdRange::all())
        );
        // 集合が変われば件数が変わる（digest の衝突に頼らない）
        let grown: BTreeSet<_> = forward.iter().copied().chain(extra).collect();
        prop_assert!(range_digest(&grown, IdRange::all()).0 >= range_digest(&forward, IdRange::all()).0);
    }

    /// 欠落は「相手にあって自分にないもの」ちょうどで、重複して求めない集合になる。
    #[test]
    fn p18_missing_is_remote_minus_local(
        local in id_set(),
        remote in prop::collection::vec(any::<[u8; 16]>(), 0..64),
    ) {
        let want = missing(&local, &remote);
        let want_set: BTreeSet<_> = want.iter().copied().collect();
        let expected: BTreeSet<_> = remote
            .iter()
            .copied()
            .filter(|id| !local.contains(id))
            .collect();
        prop_assert_eq!(want_set, expected);
        prop_assert!(want.iter().all(|id| !local.contains(id)));
        // 欠落を補えば、相手の集合をすべて持つ（Anti-Entropy の収束）
        let completed: BTreeSet<_> = local.iter().copied().chain(want).collect();
        prop_assert!(remote.iter().all(|id| completed.contains(id)));
    }

    /// 同期フレームは往復し、オブジェクトの 1 バイトの改変は hash で拒否される。
    #[test]
    fn p18_p20_object_frames_round_trip_and_reject_tampering(
        id in any::<[u8; 16]>(),
        bytes in prop::collection::vec(any::<u8>(), 1..256),
        position in any::<usize>(),
    ) {
        let hash = object_hash(&bytes);
        let frame = SyncFrame::Object {
            id,
            hash,
            bytes: bytes.clone(),
        };
        prop_assert_eq!(SyncFrame::decode(&frame.encode()), Some(frame));
        let mut tampered = bytes;
        let index = position % tampered.len();
        tampered[index] ^= 1;
        let forged = SyncFrame::Object {
            id,
            hash,
            bytes: tampered,
        };
        prop_assert_eq!(SyncFrame::decode(&forged.encode()), None);
    }

    /// 任意のバイト列を復号しても panic せず、読めたものは再符号化して読み直せる。
    #[test]
    fn nfr_sec_014_arbitrary_frames_never_panic(bytes in prop::collection::vec(any::<u8>(), 0..512)) {
        if let Some(frame) = SyncFrame::decode(&bytes) {
            prop_assert_eq!(SyncFrame::decode(&frame.encode()), Some(frame));
        }
    }
}
