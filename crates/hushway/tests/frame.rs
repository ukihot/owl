//! ストリーム上のフレーム：4 バイトの長さ（ビッグエンディアン）を前置き、上限を超えたら読まずに拒否する
//! （設計書 9.9.3・NFR-SEC-014）。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use hushway::frame::{self, FrameError, FrameReader};
use proptest::prelude::*;

const MAX: usize = 1024;

/// 複数のフレームを続けて符号化する。
fn encode_all(payloads: &[Vec<u8>]) -> Result<Vec<u8>, FrameError> {
    let mut bytes = Vec::new();
    for payload in payloads {
        bytes.extend(frame::encode(payload, MAX)?);
    }
    Ok(bytes)
}

/// 任意の位置で区切って読み込む。
fn read_in_pieces(bytes: &[u8], cuts: &[usize]) -> Result<Vec<Vec<u8>>, FrameError> {
    let mut reader = FrameReader::new(MAX);
    let mut frames = Vec::new();
    let mut start = 0;
    let mut points: Vec<usize> = cuts
        .iter()
        .map(|c| c % (bytes.len() + 1))
        .collect();
    points.sort_unstable();
    points.push(bytes.len());
    for end in points {
        frames.extend(reader.push(bytes.get(start..end).unwrap_or_default())?);
        if reader.buffered() >= frame::HEADER + MAX {
            return Err(FrameError::TooLarge { declared: 0, max: MAX });
        }
        start = end;
    }
    Ok(frames)
}

proptest! {
    #[test]
    fn frames_survive_any_split(
        payloads in prop::collection::vec(prop::collection::vec(any::<u8>(), 0..=MAX), 0..8),
        cuts in prop::collection::vec(any::<usize>(), 0..16),
    ) {
        let bytes = encode_all(&payloads)?;
        prop_assert_eq!(read_in_pieces(&bytes, &cuts)?, payloads);
    }

    #[test]
    fn nfr_sec_014_an_oversized_length_is_refused_before_its_payload(
        excess in 1_u32..=u32::MAX - 1024,
        split in 0_usize..4,
    ) {
        let declared = 1024 + excess;
        let header = declared.to_be_bytes();
        let mut reader = FrameReader::new(MAX);
        prop_assert_eq!(reader.push(&header[..split]).map(|f| f.len()), Ok(0));
        prop_assert_eq!(
            reader.push(&header[split..]),
            Err(FrameError::TooLarge { declared: u64::from(declared), max: MAX })
        );
    }
}

#[test]
fn accepts_a_frame_of_exactly_the_maximum() {
    let payload = vec![7_u8; MAX];
    let bytes = frame::encode(&payload, MAX).expect("at the limit");
    assert_eq!(bytes.len(), frame::HEADER + MAX);
    assert_eq!(FrameReader::new(MAX).push(&bytes), Ok(vec![payload]));
}

#[test]
fn refuses_to_encode_beyond_the_maximum() {
    assert_eq!(
        frame::encode(&vec![0_u8; MAX + 1], MAX),
        Err(FrameError::TooLarge { declared: 1025, max: MAX })
    );
}

#[test]
fn an_empty_frame_is_a_frame() {
    let bytes = frame::encode(&[], MAX).expect("empty");
    assert_eq!(bytes, [0, 0, 0, 0]);
    assert_eq!(FrameReader::new(MAX).push(&bytes), Ok(vec![Vec::new()]));
}

#[test]
fn a_reader_stays_refused_after_an_oversized_length() {
    let mut reader = FrameReader::new(MAX);
    let oversized = u32::try_from(MAX + 1)
        .expect("small")
        .to_be_bytes();
    assert!(reader.push(&oversized).is_err());
    let valid = frame::encode(b"ok", MAX).expect("small");
    assert!(
        reader.push(&valid).is_err(),
        "a stream that broke the limit is not resynchronised"
    );
}
