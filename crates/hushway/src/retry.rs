//! Retry による送信元アドレスの確認（RFC 9000 8.1.2、設計書 9.10.1）。
//!
//! 待ち受けた側は、トークンのない Initial に接続の状態を持たずに Retry で答える。トークンは
//! 送信元アドレス・最初の宛先の接続 ID・Retry で渡した接続 ID・発行の時刻に対する HMAC-SHA256 で、
//! 鍵は起動ごとにメモリ上で作る使い捨ての値（保存もログへの出力もしない）。

use std::fmt;
use std::net::SocketAddr;
use std::time::Duration;

use zeroize::Zeroize;

/// トークンの有効期間。Retry から次の Initial までの往復に十分な長さ。
pub const TOKEN_LIFETIME: Duration = Duration::from_secs(10);

/// 発行の時刻（ミリ秒）・最初の宛先の接続 ID の長さ・HMAC の大きさ。
const ISSUED: usize = 8;
const MAC: usize = 32;

/// トークンに署名する使い捨ての鍵。捨てるときに消す。
pub struct RetryKey([u8; 32]);

impl Drop for RetryKey {
    fn drop(&mut self) {
        self.0.zeroize();
    }
}

impl fmt::Debug for RetryKey {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("RetryKey(..)")
    }
}

impl RetryKey {
    /// 乱数から作る。
    ///
    /// # Errors
    ///
    /// 乱数を得られないとき。
    pub fn generate() -> Result<Self, boring::error::ErrorStack> {
        let mut key = [0_u8; 32];
        boring::rand::rand_bytes(&mut key)?;
        Ok(Self(key))
    }

    /// 決まった値から作る（テスト用）。
    #[must_use]
    pub const fn from_bytes(bytes: [u8; 32]) -> Self {
        Self(bytes)
    }
}

/// トークンを作る。`issued` は駆動部が始まってからの経過時間。
/// 最初の宛先の接続 ID が QUIC の上限より長ければ作らない。
#[must_use]
pub fn mint(
    key: &RetryKey,
    issued: Duration,
    from: SocketAddr,
    odcid: &[u8],
    retry_scid: &[u8],
) -> Option<Vec<u8>> {
    if odcid.len() > quiche::MAX_CONN_ID_LEN {
        return None;
    }
    let millis = u64::try_from(issued.as_millis()).ok()?;
    let mut token = Vec::with_capacity(ISSUED + 1 + odcid.len() + MAC);
    token.extend_from_slice(&millis.to_be_bytes());
    token.push(u8::try_from(odcid.len()).ok()?);
    token.extend_from_slice(odcid);
    let tag = mac(key, &token, from, retry_scid)?;
    token.extend_from_slice(&tag);
    Some(token)
}

/// トークンを確かめ、最初の宛先の接続 ID を返す。偽造・別のアドレス・期限切れなら `None`。
#[must_use]
pub fn validate(
    key: &RetryKey,
    now: Duration,
    from: SocketAddr,
    token: &[u8],
    retry_scid: &[u8],
) -> Option<Vec<u8>> {
    let (body, tag) = token.split_at_checked(token.len().checked_sub(MAC)?)?;
    let (issued, rest) = body.split_first_chunk::<ISSUED>()?;
    let (&len, odcid) = rest.split_first()?;
    if usize::from(len) != odcid.len() || odcid.len() > quiche::MAX_CONN_ID_LEN {
        return None;
    }
    let expected = mac(key, body, from, retry_scid)?;
    if !boring::memcmp::eq(&expected, tag) {
        return None;
    }
    let issued = Duration::from_millis(u64::from_be_bytes(*issued));
    let age = now.checked_sub(issued)?;
    (age <= TOKEN_LIFETIME).then(|| odcid.to_vec())
}

/// トークンの本体・送信元アドレス・Retry で渡した接続 ID に対する HMAC。
fn mac(key: &RetryKey, body: &[u8], from: SocketAddr, retry_scid: &[u8]) -> Option<[u8; MAC]> {
    let mut data = Vec::with_capacity(body.len() + 19 + 1 + retry_scid.len());
    data.extend_from_slice(body);
    match from {
        SocketAddr::V4(a) => {
            data.push(4);
            data.extend_from_slice(&a.ip().octets());
        },
        SocketAddr::V6(a) => {
            data.push(6);
            data.extend_from_slice(&a.ip().octets());
        },
    }
    data.extend_from_slice(&from.port().to_be_bytes());
    data.push(u8::try_from(retry_scid.len()).ok()?);
    data.extend_from_slice(retry_scid);
    boring::hash::hmac_sha256(&key.0, &data).ok()
}
