//! LAN 内の発見（設計書 9.10.1）：mDNS（サービス名 `_owl._udp`）。
//!
//! 広告には組織 ID から導いた不透明な値だけを載せ、帳簿名・利用者名を載せない。
//! 見つけただけの端末とは同期しない。接続しても認証が終わるまで他のストリームは開かない。
//! 依存を増やさず、DNS のパケットを直接組み立て・読む。

use std::net::{IpAddr, Ipv4Addr, Ipv6Addr, SocketAddr};

/// サービス名。
pub const SERVICE: &str = "_owl._udp.local";
/// mDNS のマルチキャストアドレスとポート。
pub const MULTICAST: (Ipv4Addr, u16) = (Ipv4Addr::new(224, 0, 0, 251), 5353);
/// `IPv6` の `mDNS` マルチキャストアドレス（`ff02::fb`）とポート。
pub const MULTICAST_V6: (Ipv6Addr, u16) = (Ipv6Addr::new(0xff02, 0, 0, 0, 0, 0, 0, 0xfb), 5353);

/// 見つけた端末。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Discovered {
    /// 不透明な組織の値（16 進の TXT）
    pub org: String,
    /// 接続先
    pub addr: SocketAddr,
}

fn encode_name(out: &mut Vec<u8>, name: &str) {
    for label in name.split('.') {
        out.push(u8::try_from(label.len()).unwrap_or(0));
        out.extend_from_slice(label.as_bytes());
    }
    out.push(0);
}

fn hex(bytes: &[u8]) -> String {
    use std::fmt::Write as _;
    bytes.iter().fold(String::new(), |mut acc, b| {
        let _ignored = write!(acc, "{b:02x}");
        acc
    })
}

/// 広告のパケット（PTR・SRV・TXT・A）。`instance` は不透明な名前、`org` は不透明な組織の値。
#[must_use]
pub fn advertisement(instance: &str, org: &[u8], addr: SocketAddr) -> Vec<u8> {
    let mut out = Vec::new();
    out.extend_from_slice(&[0, 0, 0x84, 0x00]); // 応答・権威
    out.extend_from_slice(&[0, 0, 0, 4, 0, 0, 0, 0]); // 質問 0・回答 4
    let full = format!("{instance}.{SERVICE}");
    // PTR
    encode_name(&mut out, SERVICE);
    out.extend_from_slice(&12_u16.to_be_bytes());
    out.extend_from_slice(&0x8001_u16.to_be_bytes());
    out.extend_from_slice(&120_u32.to_be_bytes());
    let mut target = Vec::new();
    encode_name(&mut target, &full);
    out.extend_from_slice(
        &u16::try_from(target.len())
            .unwrap_or(0)
            .to_be_bytes(),
    );
    out.extend_from_slice(&target);
    // SRV
    encode_name(&mut out, &full);
    out.extend_from_slice(&33_u16.to_be_bytes());
    out.extend_from_slice(&0x8001_u16.to_be_bytes());
    out.extend_from_slice(&120_u32.to_be_bytes());
    let mut srv = Vec::new();
    srv.extend_from_slice(&0_u16.to_be_bytes());
    srv.extend_from_slice(&0_u16.to_be_bytes());
    srv.extend_from_slice(&addr.port().to_be_bytes());
    encode_name(&mut srv, &format!("{instance}.local"));
    out.extend_from_slice(
        &u16::try_from(srv.len())
            .unwrap_or(0)
            .to_be_bytes(),
    );
    out.extend_from_slice(&srv);
    // TXT（org の不透明な値だけ）
    encode_name(&mut out, &full);
    out.extend_from_slice(&16_u16.to_be_bytes());
    out.extend_from_slice(&0x8001_u16.to_be_bytes());
    out.extend_from_slice(&120_u32.to_be_bytes());
    let txt = format!("org={}", hex(org));
    out.extend_from_slice(
        &u16::try_from(txt.len() + 1)
            .unwrap_or(0)
            .to_be_bytes(),
    );
    out.push(u8::try_from(txt.len()).unwrap_or(0));
    out.extend_from_slice(txt.as_bytes());
    // A / AAAA
    encode_name(&mut out, &format!("{instance}.local"));
    match addr.ip() {
        IpAddr::V4(v4) => {
            out.extend_from_slice(&1_u16.to_be_bytes());
            out.extend_from_slice(&0x8001_u16.to_be_bytes());
            out.extend_from_slice(&120_u32.to_be_bytes());
            out.extend_from_slice(&4_u16.to_be_bytes());
            out.extend_from_slice(&v4.octets());
        },
        IpAddr::V6(v6) => {
            out.extend_from_slice(&28_u16.to_be_bytes());
            out.extend_from_slice(&0x8001_u16.to_be_bytes());
            out.extend_from_slice(&120_u32.to_be_bytes());
            out.extend_from_slice(&16_u16.to_be_bytes());
            out.extend_from_slice(&v6.octets());
        },
    }
    out
}

/// 問い合わせのパケット（PTR）。
#[must_use]
pub fn query() -> Vec<u8> {
    let mut out = Vec::new();
    out.extend_from_slice(&[0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0]);
    encode_name(&mut out, SERVICE);
    out.extend_from_slice(&12_u16.to_be_bytes());
    out.extend_from_slice(&1_u16.to_be_bytes());
    out
}

fn read_name(packet: &[u8], mut at: usize) -> Option<(String, usize)> {
    let mut labels = Vec::new();
    let mut jumped = None;
    for _ in 0..32 {
        let len = usize::from(*packet.get(at)?);
        if len == 0 {
            return Some((labels.join("."), jumped.unwrap_or(at + 1)));
        }
        if len & 0xc0 == 0xc0 {
            let next = usize::from(*packet.get(at + 1)?);
            jumped = jumped.or(Some(at + 2));
            at = ((len & 0x3f) << 8) | next;
            continue;
        }
        let label = packet.get(at + 1..at + 1 + len)?;
        labels.push(String::from_utf8_lossy(label).into_owned());
        at += 1 + len;
    }
    None
}

/// 広告のパケットから、組織の値と接続先を取り出す。読めなければ `None`。
#[must_use]
pub fn parse_advertisement(packet: &[u8]) -> Option<Discovered> {
    if packet.len() < 12 {
        return None;
    }
    let questions = usize::from(u16::from_be_bytes([*packet.get(4)?, *packet.get(5)?]));
    let answers = usize::from(u16::from_be_bytes([*packet.get(6)?, *packet.get(7)?]));
    let mut at = 12;
    for _ in 0..questions {
        let (_, next) = read_name(packet, at)?;
        at = next + 4;
    }
    let mut org = None;
    let mut port = None;
    let mut ip = None;
    for _ in 0..answers {
        let (name, next) = read_name(packet, at)?;
        let kind = u16::from_be_bytes([*packet.get(next)?, *packet.get(next + 1)?]);
        let rdlen =
            usize::from(u16::from_be_bytes([*packet.get(next + 8)?, *packet.get(next + 9)?]));
        let rdata = packet.get(next + 10..next + 10 + rdlen)?;
        match kind {
            33 if name.ends_with(SERVICE) && rdata.len() >= 7 => {
                port = Some(u16::from_be_bytes([*rdata.get(4)?, *rdata.get(5)?]));
            },
            16 if name.ends_with(SERVICE) => {
                let mut rest = rdata;
                while let Some((&len, tail)) = rest.split_first() {
                    let (text, more) = tail.split_at_checked(usize::from(len))?;
                    if let Some(value) = String::from_utf8_lossy(text).strip_prefix("org=") {
                        org = Some(value.to_owned());
                    }
                    rest = more;
                }
            },
            1 if rdata.len() == 4 => {
                ip = Some(IpAddr::V4(Ipv4Addr::new(
                    *rdata.first()?,
                    *rdata.get(1)?,
                    *rdata.get(2)?,
                    *rdata.get(3)?,
                )));
            },
            28 if rdata.len() == 16 => {
                let mut octets = [0_u8; 16];
                octets.copy_from_slice(rdata);
                ip = Some(IpAddr::V6(Ipv6Addr::from(octets)));
            },
            _ => {},
        }
        at = next + 10 + rdlen;
    }
    Some(Discovered {
        org: org?,
        addr: SocketAddr::from((ip?, port?)),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn advertisement_round_trips_without_names() {
        let packet =
            advertisement("abc123", &[0xde, 0xad], SocketAddr::from(([192, 168, 1, 2], 4433)));
        let found = parse_advertisement(&packet).expect("parse");
        assert_eq!(found.org, "dead");
        assert_eq!(found.addr, SocketAddr::from(([192, 168, 1, 2], 4433)));
        assert!(!String::from_utf8_lossy(&packet).contains("book"));
    }

    #[test]
    fn ipv6_advertisement_round_trips() {
        let addr = SocketAddr::from((Ipv6Addr::new(0xfe80, 0, 0, 0, 1, 2, 3, 4), 4433));
        let packet = advertisement("abc123", &[0xde, 0xad], addr);
        let found = parse_advertisement(&packet).expect("parse");
        assert_eq!(found.addr, addr);
    }

    #[test]
    fn garbage_is_rejected() {
        assert_eq!(parse_advertisement(&[0; 4]), None);
        assert_eq!(parse_advertisement(&query()), None);
    }
}
