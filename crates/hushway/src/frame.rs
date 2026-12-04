//! ストリーム上のフレーム：4 バイトの長さ（ビッグエンディアン）＋中身（設計書 9.9.3）。
//!
//! 受信側は長さを読んだ時点で上限と比べ、超えていれば中身を読まずに拒否する（NFR-SEC-014）。
//! 一度上限を破ったストリームは同期し直さない。

use std::fmt;

/// 長さの欄のバイト数。
pub const HEADER: usize = 4;

/// フレームの失敗。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FrameError {
    /// 宣言された長さが上限を超える。
    TooLarge {
        /// 宣言された長さ
        declared: u64,
        /// 上限
        max: usize,
    },
}

impl fmt::Display for FrameError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::TooLarge { declared, max } => {
                write!(f, "a frame of {declared} bytes exceeds the limit of {max}")
            },
        }
    }
}

impl std::error::Error for FrameError {}

/// 中身をフレームにする。
///
/// # Errors
///
/// 中身が `max` を超えるとき。
pub fn encode(payload: &[u8], max: usize) -> Result<Vec<u8>, FrameError> {
    let too_large = || FrameError::TooLarge {
        declared: u64::try_from(payload.len()).unwrap_or(u64::MAX),
        max,
    };
    if payload.len() > max {
        return Err(too_large());
    }
    let length = u32::try_from(payload.len()).map_err(|_| too_large())?;
    let mut bytes = Vec::with_capacity(HEADER + payload.len());
    bytes.extend_from_slice(&length.to_be_bytes());
    bytes.extend_from_slice(payload);
    Ok(bytes)
}

/// 区切られて届くバイト列からフレームを取り出す。
#[derive(Debug)]
pub struct FrameReader {
    max: usize,
    buf: Vec<u8>,
    broken: Option<FrameError>,
}

impl FrameReader {
    /// 中身の上限を決めて作る。
    #[must_use]
    pub const fn new(max: usize) -> Self {
        Self { max, buf: Vec::new(), broken: None }
    }

    /// 届いたバイト列を足し、そろったフレームの中身を返す。
    ///
    /// # Errors
    ///
    /// 上限を超える長さが宣言されたとき（以後も拒否し続ける）。
    pub fn push(&mut self, bytes: &[u8]) -> Result<Vec<Vec<u8>>, FrameError> {
        if let Some(e) = self.broken {
            return Err(e);
        }
        self.buf.extend_from_slice(bytes);
        let mut frames = Vec::new();
        let mut consumed = 0;
        while let Some(&header) = self
            .buf
            .get(consumed..)
            .and_then(|rest| rest.first_chunk::<HEADER>())
        {
            let declared = u32::from_be_bytes(header);
            let length = usize::try_from(declared)
                .ok()
                .filter(|&n| n <= self.max);
            let Some(length) = length else {
                let e = FrameError::TooLarge {
                    declared: u64::from(declared),
                    max: self.max,
                };
                self.broken = Some(e);
                self.buf = Vec::new();
                return Err(e);
            };
            let start = consumed + HEADER;
            let Some(payload) = self.buf.get(start..start + length) else {
                break;
            };
            frames.push(payload.to_vec());
            consumed = start + length;
        }
        drop(self.buf.drain(..consumed));
        Ok(frames)
    }

    /// まだフレームにならず持っているバイト数。
    #[must_use]
    pub const fn buffered(&self) -> usize {
        self.buf.len()
    }
}
