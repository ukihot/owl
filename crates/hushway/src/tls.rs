//! 使い捨ての TLS の身元と、QUIC の接続の設定（設計書 9.10.1）。
//!
//! 証明書は起動ごとにメモリ上で作る自己署名のもので、保存も再利用もしない。
//! 証明書の検証では相手を認証しない。相手の認証はチャネルバインディング（[`crate::exporter`]）で行う。

use std::fmt;

use boring::asn1::Asn1Time;
use boring::bn::{BigNum, MsbOption};
use boring::ec::{EcGroup, EcKey};
use boring::error::ErrorStack;
use boring::hash::MessageDigest;
use boring::nid::Nid;
use boring::pkey::{PKey, Private};
use boring::ssl::{SslContextBuilder, SslMethod, SslVersion};
use boring::x509::{X509, X509NameBuilder};

/// 接続が黙っていられる時間の上限（ミリ秒）。
const MAX_IDLE_TIMEOUT_MS: u64 = 30_000;

/// 起動ごとにメモリ上で作る、自己署名の証明書と秘密鍵（P-256）。`Debug` でも中身を出さない。
pub struct EphemeralIdentity {
    key: PKey<Private>,
    certificate: X509,
    der: Vec<u8>,
}

impl fmt::Debug for EphemeralIdentity {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("EphemeralIdentity(..)")
    }
}

/// TLS と QUIC の設定の失敗。
#[derive(Debug)]
pub enum TlsError {
    /// 鍵・証明書・TLS の文脈を作れなかった。
    Boring(ErrorStack),
    /// QUIC の設定を作れなかった。
    Quic(quiche::Error),
}

impl fmt::Display for TlsError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Boring(e) => write!(f, "TLS: {e}"),
            Self::Quic(e) => write!(f, "QUIC: {e}"),
        }
    }
}

impl std::error::Error for TlsError {}

impl From<ErrorStack> for TlsError {
    fn from(e: ErrorStack) -> Self {
        Self::Boring(e)
    }
}

impl From<quiche::Error> for TlsError {
    fn from(e: quiche::Error) -> Self {
        Self::Quic(e)
    }
}

impl EphemeralIdentity {
    /// 新しい鍵と証明書を作る。
    ///
    /// # Errors
    ///
    /// 鍵または証明書を作れないとき。
    pub fn generate() -> Result<Self, TlsError> {
        let group = EcGroup::from_curve_name(Nid::X9_62_PRIME256V1)?;
        let key = PKey::from_ec_key(EcKey::generate(&group)?)?;
        let mut name = X509NameBuilder::new()?;
        name.append_entry_by_nid(Nid::COMMONNAME, "owl-peer")?;
        let name = name.build();
        let mut serial = BigNum::new()?;
        serial.rand(127, MsbOption::MAYBE_ZERO, false)?;
        let mut builder = X509::builder()?;
        builder.set_version(2)?;
        builder.set_serial_number(serial.to_asn1_integer()?.as_ref())?;
        builder.set_subject_name(&name)?;
        builder.set_issuer_name(&name)?;
        builder.set_pubkey(&key)?;
        builder.set_not_before(Asn1Time::days_from_now(0)?.as_ref())?;
        builder.set_not_after(Asn1Time::days_from_now(1)?.as_ref())?;
        builder.sign(&key, MessageDigest::sha256())?;
        let certificate = builder.build();
        let der = certificate.to_der()?;
        Ok(Self { key, certificate, der })
    }

    /// 証明書（DER）。
    #[must_use]
    pub fn certificate_der(&self) -> &[u8] {
        &self.der
    }
}

/// TLS 1.3 だけを使う文脈。身元があれば証明書と鍵を載せる。
fn tls_context(identity: Option<&EphemeralIdentity>) -> Result<SslContextBuilder, TlsError> {
    let mut builder = SslContextBuilder::new(SslMethod::tls())?;
    builder.set_min_proto_version(Some(SslVersion::TLS1_3))?;
    builder.set_max_proto_version(Some(SslVersion::TLS1_3))?;
    if let Some(identity) = identity {
        builder.set_private_key(&identity.key)?;
        builder.set_certificate(&identity.certificate)?;
        builder.check_private_key()?;
    }
    Ok(builder)
}

/// 両端に共通の設定：ALPN `owl/1`・接続の移行の無効化・証明書による相手の認証をしない。
fn quic_config(context: SslContextBuilder) -> Result<quiche::Config, TlsError> {
    let mut config =
        quiche::Config::with_boring_ssl_ctx_builder(quiche::PROTOCOL_VERSION, context)?;
    config.set_application_protos(&[crate::ALPN])?;
    // 自己署名の使い捨ての証明書なので検証しない。相手の認証はチャネルバインディングで行う（9.10.2）
    config.verify_peer(false);
    // 接続の移行は使わない。これは脆弱性の修正の代わりではない（9.10.1）
    config.set_disable_active_migration(true);
    config.set_max_idle_timeout(MAX_IDLE_TIMEOUT_MS);
    // ponytail: 認証と Gossip に足りる固定値。原本の転送（9.11.8）で帯域制御と合わせて見直す
    config.set_initial_max_data(1 << 20);
    config.set_initial_max_stream_data_bidi_local(256 << 10);
    config.set_initial_max_stream_data_bidi_remote(256 << 10);
    config.set_initial_max_streams_bidi(16);
    // 各端末が自分の Gossip を送る単方向ストリーム（9.11.2）と、転送の予備
    config.set_initial_max_streams_uni(4);
    config.set_initial_max_stream_data_uni(64 << 10);
    Ok(config)
}

/// 待ち受ける側の設定。
///
/// # Errors
///
/// TLS の文脈または QUIC の設定を作れないとき。
pub fn server_config(identity: &EphemeralIdentity) -> Result<quiche::Config, TlsError> {
    quic_config(tls_context(Some(identity))?)
}

/// 接続する側の設定。
///
/// # Errors
///
/// TLS の文脈または QUIC の設定を作れないとき。
pub fn client_config() -> Result<quiche::Config, TlsError> {
    quic_config(tls_context(None)?)
}
