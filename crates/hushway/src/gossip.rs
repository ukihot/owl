//! Gossip（設計書 9.11.2）：自端末の Manifest が更新されたことを `{ Peer ID, seq, Manifest の ObjectHash }` で知らせる。
//!
//! Gossip は同期のきっかけにすぎず、正しさの根拠にしない。取りこぼしや偽りは Anti-Entropy と
//! owl による Manifest の検証で補う（FR-SYN-004）。秘密・平文の会計データ・Exporter の値は載せない。
//!
//! 届いた告知は、新しければ owl に知らせ、送ってきた端末以外に中継する（直接つながっていない端末にも届く）。
//! 中継された告知は検証できないので、告知した本人から直接届いたものを常に優先する
//! （大きすぎる seq を中継されても、本人の告知を黙らせられない）。

use std::collections::{HashMap, VecDeque};
use std::fmt;

use crate::auth::PeerId;

/// Manifest の `ObjectHash` の長さの上限（アルゴリズム ID と版を含む表現）。
pub const MAX_HASH: usize = 64;
/// Discovery Lease の告知（owl が署名した不透明なバイト列）の上限（6.21.5）。
/// hushway は中身を解釈せず、owl が署名と Membership を検証する。
pub const MAX_LEASE_ANNOUNCEMENT: usize = 1024;
/// 告知のフレームの中身の上限。
pub const GOSSIP_FRAME_MAX: usize = 1 + MAX_LEASE_ANNOUNCEMENT;
/// 覚えておく Lease 告知の上限（古いものから忘れる）。
const MAX_KNOWN_LEASES: usize = 256;

const TAG_ENTRY: u8 = 1;
const TAG_LEASE: u8 = 2;

/// Manifest の `ObjectHash`。hushway は中身を解釈しない。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ManifestHash(Vec<u8>);

impl ManifestHash {
    /// 1 バイト以上 [`MAX_HASH`] バイト以下なら作る。
    #[must_use]
    pub fn new(bytes: Vec<u8>) -> Option<Self> {
        (1..=MAX_HASH)
            .contains(&bytes.len())
            .then_some(Self(bytes))
    }

    /// バイト列。
    #[must_use]
    pub fn as_bytes(&self) -> &[u8] {
        &self.0
    }
}

/// 一つの告知。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GossipEntry {
    /// Manifest を更新した端末
    pub origin: PeerId,
    /// その端末の Manifest の番号
    pub seq: u64,
    /// その Manifest の `ObjectHash`
    pub hash: ManifestHash,
}

/// 告知を読めない。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GossipError {
    /// 種類・長さが仕様に合わない
    Malformed,
}

impl fmt::Display for GossipError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Malformed => f.write_str("malformed gossip entry"),
        }
    }
}

impl std::error::Error for GossipError {}

impl GossipEntry {
    /// バイト列にする：種類（1）・端末（16）・seq（8、ビッグエンディアン）・ハッシュ。
    #[must_use]
    pub fn encode(&self) -> Vec<u8> {
        [&[TAG_ENTRY][..], &self.origin.0, &self.seq.to_be_bytes(), self.hash.as_bytes()].concat()
    }

    /// バイト列から読む。
    ///
    /// # Errors
    ///
    /// 種類・長さが仕様に合わないとき。
    pub fn decode(bytes: &[u8]) -> Result<Self, GossipError> {
        let Some((&TAG_ENTRY, rest)) = bytes.split_first() else {
            return Err(GossipError::Malformed);
        };
        let (origin, rest) = rest
            .split_first_chunk::<16>()
            .ok_or(GossipError::Malformed)?;
        let (seq, hash) = rest
            .split_first_chunk::<8>()
            .ok_or(GossipError::Malformed)?;
        Ok(Self {
            origin: PeerId(*origin),
            seq: u64::from_be_bytes(*seq),
            hash: ManifestHash::new(hash.to_vec()).ok_or(GossipError::Malformed)?,
        })
    }
}

/// Gossip ストリームのフレーム：Manifest の告知か、Discovery Lease の告知。
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum GossipFrame {
    /// Manifest の告知
    Entry(GossipEntry),
    /// Discovery Lease の告知（owl が署名した不透明なバイト列。中身は解釈しない）
    Lease(Vec<u8>),
}

impl GossipFrame {
    /// バイト列にする（先頭 1 バイトが種類）。
    #[must_use]
    pub fn encode(&self) -> Vec<u8> {
        match self {
            Self::Entry(entry) => entry.encode(),
            Self::Lease(announcement) => [&[TAG_LEASE][..], announcement].concat(),
        }
    }

    /// バイト列から読む。空・上限を超える Lease 告知と未知の種類は拒否する。
    ///
    /// # Errors
    ///
    /// 種類・長さが仕様に合わないとき。
    pub fn decode(bytes: &[u8]) -> Result<Self, GossipError> {
        match bytes.split_first() {
            Some((&TAG_ENTRY, _)) => GossipEntry::decode(bytes).map(Self::Entry),
            Some((&TAG_LEASE, announcement))
                if !announcement.is_empty() && announcement.len() <= MAX_LEASE_ANNOUNCEMENT =>
            {
                Ok(Self::Lease(announcement.to_vec()))
            },
            _ => Err(GossipError::Malformed),
        }
    }
}

/// 届いた告知の扱い。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Heard {
    /// 知っている、古い、または自分についての告知なので何もしない
    Ignored,
    /// owl に知らせるが、中継しない（同じ seq で違うハッシュ。判断は owl が Manifest で行う）
    Notify,
    /// owl に知らせ、送ってきた端末以外に中継する
    NotifyAndRelay,
}

/// 端末ごとの最新の告知。
#[derive(Debug)]
pub struct Rumors {
    local: PeerId,
    latest: HashMap<PeerId, GossipEntry>,
    leases: VecDeque<Vec<u8>>,
}

impl Rumors {
    /// 自分の Peer ID を決めて作る。
    #[must_use]
    pub fn new(local: PeerId) -> Self {
        Self {
            local,
            latest: HashMap::new(),
            leases: VecDeque::new(),
        }
    }

    /// 自端末の Manifest の更新を記録し、送る告知を返す。
    pub fn announce(&mut self, seq: u64, hash: ManifestHash) -> GossipEntry {
        let entry = GossipEntry { origin: self.local, seq, hash };
        let _previous = self.latest.insert(self.local, entry.clone());
        entry
    }

    /// 端末 `from` から届いた告知を判断する。
    pub fn hear(&mut self, from: PeerId, entry: GossipEntry) -> Heard {
        if entry.origin == self.local {
            return Heard::Ignored;
        }
        let direct = from == entry.origin;
        let heard = match self.latest.get(&entry.origin) {
            Some(known) if *known == entry => Heard::Ignored,
            None => Heard::NotifyAndRelay,
            Some(_) if direct => Heard::NotifyAndRelay,
            Some(known) if entry.seq > known.seq => Heard::NotifyAndRelay,
            Some(known) if entry.seq == known.seq => Heard::Notify,
            Some(_) => Heard::Ignored,
        };
        if heard == Heard::NotifyAndRelay {
            let _previous = self.latest.insert(entry.origin, entry);
        }
        heard
    }

    /// 自端末の Discovery Lease の告知を覚える（新しく認証した端末へ渡すため）。
    pub fn announce_lease(&mut self, announcement: Vec<u8>) {
        self.remember_lease(announcement);
    }

    /// Lease の告知を聞く。初めてのものだけ `true`（owl に知らせて中継する）。
    /// 中身の検証は owl が行う。ここでは重複の中継だけを止める。
    pub fn hear_lease(&mut self, announcement: Vec<u8>) -> bool {
        if self.leases.contains(&announcement) {
            false
        } else {
            self.remember_lease(announcement);
            true
        }
    }

    fn remember_lease(&mut self, announcement: Vec<u8>) {
        if announcement.is_empty()
            || announcement.len() > MAX_LEASE_ANNOUNCEMENT
            || self.leases.contains(&announcement)
        {
            return;
        }
        self.leases.push_back(announcement);
        while self.leases.len() > MAX_KNOWN_LEASES {
            let _forgotten = self.leases.pop_front();
        }
    }

    /// 知っている Lease の告知。新しく認証した端末に追いつかせるために送る。
    #[must_use]
    pub fn known_leases(&self) -> Vec<Vec<u8>> {
        self.leases.iter().cloned().collect()
    }

    /// 知っている最新の告知（端末の ID の順）。新しく認証した端末に追いつかせるために送る。
    #[must_use]
    pub fn known(&self) -> Vec<GossipEntry> {
        let mut entries: Vec<GossipEntry> = self.latest.values().cloned().collect();
        entries.sort_by_key(|e| e.origin.0);
        entries
    }
}
