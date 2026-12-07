//! ストリームごとの送信待ちの列：一度に書けなかった残りを持ち越し、相手が読まなければ上限で止める。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use hushway::outbox::{Outbox, Overflow};
use proptest::prelude::*;

/// 流量制御の窓に `room` バイトだけ空きがある相手。空きがなくなれば `Done`。
fn writer(
    sink: &mut Vec<u8>,
    mut room: usize,
) -> impl FnMut(&[u8]) -> Result<usize, quiche::Error> + '_ {
    move |bytes| {
        if room == 0 {
            return Err(quiche::Error::Done);
        }
        let n = bytes.len().min(room);
        room -= n;
        sink.extend_from_slice(&bytes[..n]);
        Ok(n)
    }
}

#[test]
fn a_short_write_keeps_the_rest_for_later_in_order() {
    let mut outbox = Outbox::new(100);
    let mut sink = Vec::new();
    outbox.push(b"hello ").expect("room");
    outbox.push(b"world").expect("room");
    outbox
        .pump(writer(&mut sink, 4))
        .expect("written");
    assert_eq!(sink, b"hell");
    assert_eq!(outbox.len(), 7);
    outbox
        .pump(writer(&mut sink, 0))
        .expect("nothing writable is not a failure");
    assert_eq!(outbox.len(), 7);
    outbox
        .pump(writer(&mut sink, 100))
        .expect("written");
    assert_eq!(sink, b"hello world");
    assert!(outbox.is_empty());
}

#[test]
fn pumping_writes_until_the_stream_is_full() {
    let mut outbox = Outbox::new(100);
    let mut sink = Vec::new();
    outbox.push(&[1; 10]).expect("room");
    let mut calls = 0;
    outbox
        .pump(|bytes| {
            calls += 1;
            if sink.len() >= 6 {
                return Err(quiche::Error::Done);
            }
            sink.extend_from_slice(&bytes[..3]);
            Ok(3)
        })
        .expect("written");
    assert_eq!(sink.len(), 6, "two writes of three bytes fit");
    assert_eq!(outbox.len(), 4);
    assert_eq!(calls, 3);
}

#[test]
fn nfr_sec_014_a_peer_that_never_reads_hits_the_limit_and_nothing_partial_is_queued() {
    let mut outbox = Outbox::new(10);
    outbox.push(&[0; 6]).expect("room");
    assert_eq!(outbox.push(&[0; 5]), Err(Overflow));
    assert_eq!(outbox.len(), 6, "the frame that does not fit is not queued in part");
    outbox
        .push(&[0; 4])
        .expect("exactly the limit fits");
    assert_eq!(outbox.len(), 10);
}

#[test]
fn a_failure_other_than_done_is_reported_and_keeps_the_queue() {
    let mut outbox = Outbox::new(10);
    outbox.push(b"abc").expect("room");
    assert_eq!(
        outbox.pump(|_| Err(quiche::Error::StreamStopped(0))),
        Err(quiche::Error::StreamStopped(0))
    );
    assert_eq!(outbox.len(), 3);
}

#[test]
fn an_empty_outbox_does_not_write() {
    let mut outbox = Outbox::new(10);
    outbox
        .pump(|_| panic!("nothing to write"))
        .expect("nothing to do");
}

proptest! {
    #[test]
    fn whatever_the_writes_accept_the_bytes_arrive_once_and_in_order(
        chunks in proptest::collection::vec(proptest::collection::vec(any::<u8>(), 0..20), 0..10),
        rooms in proptest::collection::vec(0_usize..8, 1..40),
    ) {
        let mut outbox = Outbox::new(usize::MAX);
        let mut sink = Vec::new();
        let expected: Vec<u8> = chunks.concat();
        for chunk in &chunks {
            outbox.push(chunk).expect("unbounded");
        }
        for &room in &rooms {
            outbox.pump(writer(&mut sink, room)).expect("written");
            prop_assert_eq!(sink.len() + outbox.len(), expected.len());
        }
        outbox.pump(writer(&mut sink, usize::MAX)).expect("written");
        prop_assert_eq!(sink, expected);
    }
}
