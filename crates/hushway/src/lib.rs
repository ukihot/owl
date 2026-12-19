//! hushway：OWL の Peer 同士をつなぐ QUIC（Raw QUIC・ALPN `owl/1`）の専用通信路。
//!
//! 会計・税務・法定保存の判断は持たない。扱うのは暗号化済みのオブジェクトと識別子だけで、
//! 平文の会計データと、データを復号できる鍵・Peer の身元を表す鍵は受け取らない（設計書 9.9.2）。
//! 持つ鍵は、起動ごとにメモリ上で作る使い捨ての TLS 鍵だけ（[`tls::EphemeralIdentity`]）。

pub mod auth;
pub mod discovery;
pub mod exporter;
pub mod frame;
pub mod gossip;
pub mod ipc;
pub mod mdns;
pub mod mesh;
pub mod node;
pub mod outbox;
pub mod retry;
pub mod sync;
pub mod tls;

/// ALPN。HTTP/3 は使わない（設計書 9.10.1）。
pub const ALPN: &[u8] = b"owl/1";
