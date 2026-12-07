//! Retry のトークン（RFC 9000 8.1.2、設計書 9.10.1）：送信元アドレスの確認。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use std::net::SocketAddr;
use std::time::Duration;

use hushway::retry::{RetryKey, TOKEN_LIFETIME, mint, validate};
use proptest::prelude::*;

const KEY: RetryKey = RetryKey::from_bytes([7; 32]);
const ODCID: &[u8] = &[0xd0; 8];
const RETRY_SCID: &[u8] = &[0x5c; 20];
const T0: Duration = Duration::from_secs(100);

fn addr(s: &str) -> SocketAddr {
    s.parse().expect("an address")
}

fn token() -> Vec<u8> {
    mint(&KEY, T0, addr("192.168.1.12:51820"), ODCID, RETRY_SCID).expect("a token")
}

#[test]
fn nfr_sec_014_a_token_returns_the_original_connection_id_to_the_address_it_was_issued_to() {
    assert_eq!(
        validate(&KEY, T0, addr("192.168.1.12:51820"), &token(), RETRY_SCID),
        Some(ODCID.to_vec())
    );
}

#[test]
fn nfr_sec_014_a_token_is_refused_from_another_address_or_port() {
    for other in ["192.168.1.13:51820", "192.168.1.12:51821", "[::1]:51820"] {
        assert_eq!(validate(&KEY, T0, addr(other), &token(), RETRY_SCID), None, "{other}");
    }
}

#[test]
fn nfr_sec_014_a_token_is_bound_to_the_connection_id_given_in_the_retry() {
    assert_eq!(validate(&KEY, T0, addr("192.168.1.12:51820"), &token(), &[0x5d; 20]), None);
}

#[test]
fn nfr_sec_014_a_token_from_another_key_is_refused() {
    let other = RetryKey::from_bytes([8; 32]);
    assert_eq!(validate(&other, T0, addr("192.168.1.12:51820"), &token(), RETRY_SCID), None);
}

#[test]
fn a_token_expires_after_its_lifetime_and_is_never_valid_before_it_was_issued() {
    let from = addr("192.168.1.12:51820");
    assert!(validate(&KEY, T0 + TOKEN_LIFETIME, from, &token(), RETRY_SCID).is_some());
    assert_eq!(
        validate(&KEY, T0 + TOKEN_LIFETIME + Duration::from_millis(1), from, &token(), RETRY_SCID),
        None
    );
    assert_eq!(validate(&KEY, Duration::from_millis(99_999), from, &token(), RETRY_SCID), None);
}

#[test]
fn an_empty_or_truncated_token_is_refused() {
    let from = addr("192.168.1.12:51820");
    let full = token();
    for len in 0..full.len() {
        assert_eq!(validate(&KEY, T0, from, &full[..len], RETRY_SCID), None, "{len} bytes");
    }
}

#[test]
fn an_overlong_original_connection_id_gets_no_token() {
    let from = addr("192.168.1.12:51820");
    assert!(mint(&KEY, T0, from, &[0; quiche::MAX_CONN_ID_LEN], RETRY_SCID).is_some());
    assert!(mint(&KEY, T0, from, &[0; quiche::MAX_CONN_ID_LEN + 1], RETRY_SCID).is_none());
}

#[test]
fn generated_keys_differ() {
    let a = RetryKey::generate().expect("random");
    let b = RetryKey::generate().expect("random");
    let from = addr("192.168.1.12:51820");
    let minted = mint(&a, T0, from, ODCID, RETRY_SCID).expect("a token");
    assert!(validate(&a, T0, from, &minted, RETRY_SCID).is_some());
    assert!(validate(&b, T0, from, &minted, RETRY_SCID).is_none());
}

#[test]
fn the_key_is_not_shown_in_debug_output() {
    assert_eq!(format!("{KEY:?}"), "RetryKey(..)");
}

proptest! {
    #[test]
    fn nfr_sec_014_any_change_to_a_token_is_refused(
        odcid in proptest::collection::vec(any::<u8>(), 0..=quiche::MAX_CONN_ID_LEN),
        flips in proptest::collection::vec((any::<prop::sample::Index>(), 1_u8..), 0..3),
    ) {
        let from = addr("10.0.0.2:4433");
        let mut minted = mint(&KEY, T0, from, &odcid, RETRY_SCID).expect("a token");
        for (at, mask) in &flips {
            let i = at.index(minted.len());
            minted[i] ^= mask;
        }
        let checked = validate(&KEY, T0, from, &minted, RETRY_SCID);
        // 同じ位置を 2 度反転すると元に戻り得るので、結果は「元のままなら受理」で判断する
        let original = mint(&KEY, T0, from, &odcid, RETRY_SCID).expect("a token");
        prop_assert_eq!(checked.is_some(), minted == original);
        if minted == original {
            prop_assert_eq!(checked, Some(odcid));
        }
    }
}
