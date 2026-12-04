//! チャネルバインディングに使う TLS Exporter の値（設計書 9.10.2、RFC 5705・RFC 8446 7.5）。
//!
//! quiche の公開 API（`Connection` の `AsMut<boring::ssl::SslRef>`）と、boring の公開 API
//! （`SslRef::export_keying_material`）だけを使う。内部 API にも unsafe にも依存しない。
//! 値はログに出さず、保存せず、Gossip で共有しない（CR2）。手放すときにメモリを消す。

use std::fmt;

use zeroize::Zeroize;

/// Exporter のラベル。
pub const LABEL: &str = "EXPORTER-owl-peer-auth";

/// Exporter の値の長さ（バイト）。
pub const LENGTH: usize = 32;

/// 接続ごとに異なる Exporter の値。`Debug` でも中身を出さない。
pub struct Exporter([u8; LENGTH]);

impl Exporter {
    /// 認証の署名に渡すための値。
    #[must_use]
    pub const fn as_bytes(&self) -> &[u8; LENGTH] {
        &self.0
    }
}

impl Drop for Exporter {
    fn drop(&mut self) {
        self.0.zeroize();
    }
}

impl fmt::Debug for Exporter {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("Exporter(..)")
    }
}

/// Exporter の値を取り出せない理由。
#[derive(Debug)]
pub enum ExporterError {
    /// ハンドシェイクが終わっていない（値がまだ決まっていない）。
    HandshakeIncomplete,
    /// TLS が値を導出できなかった。
    Tls(boring::error::ErrorStack),
}

impl fmt::Display for ExporterError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::HandshakeIncomplete => f.write_str("the TLS handshake has not completed"),
            Self::Tls(e) => write!(f, "TLS exporter: {e}"),
        }
    }
}

impl std::error::Error for ExporterError {}

/// Peer の認証に使う Exporter の値を取り出す（ラベル [`LABEL`]・文脈は空・[`LENGTH`] バイト）。
///
/// # Errors
///
/// ハンドシェイクが終わっていない、または TLS が値を導出できないとき。
pub fn peer_auth_exporter(conn: &mut quiche::Connection) -> Result<Exporter, ExporterError> {
    if !conn.is_established() {
        return Err(ExporterError::HandshakeIncomplete);
    }
    let mut value = Exporter([0; LENGTH]);
    let ssl: &mut boring::ssl::SslRef = conn.as_mut();
    ssl.export_keying_material(&mut value.0, LABEL, Some(&[]))
        .map_err(ExporterError::Tls)?;
    Ok(value)
}
