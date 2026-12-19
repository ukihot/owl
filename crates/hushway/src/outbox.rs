//! ストリームごとの送信待ちの列。
//!
//! QUIC の流量制御でストリームに一度に書けなかったときは、残りを順に溜めて書けるようになったら続きを送る。
//! 相手が読まずに溜まり続ける量には上限を置き、超えたら呼び出し側が接続を切る。
//! 優先フレーム（構成員の変更・鍵の更新を含む Tx、9.11.5）は、送りかけのフレームの直後に入る。

use std::collections::VecDeque;

/// 上限を超えた。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Overflow;

/// 一つのストリームの送信待ち。フレーム単位で持ち、先頭だけ送りかけがありうる。
#[derive(Debug)]
pub struct Outbox {
    frames: VecDeque<Vec<u8>>,
    sent: usize,
    queued: usize,
    limit: usize,
}

impl Outbox {
    /// 溜められる上限のバイト数を決めて作る。
    #[must_use]
    pub const fn new(limit: usize) -> Self {
        Self {
            frames: VecDeque::new(),
            sent: 0,
            queued: 0,
            limit,
        }
    }

    /// 末尾に足す。上限を超えるなら何も足さずに [`Overflow`]。
    ///
    /// # Errors
    ///
    /// 溜まっている量と合わせて上限を超えるとき。
    pub fn push(&mut self, bytes: &[u8]) -> Result<(), Overflow> {
        self.check(bytes)?;
        self.queued += bytes.len();
        self.frames.push_back(bytes.to_vec());
        Ok(())
    }

    /// 優先フレームを送りかけの直後に入れる（9.11.5）。
    ///
    /// # Errors
    ///
    /// 溜まっている量と合わせて上限を超えるとき。
    pub fn push_priority(&mut self, bytes: &[u8]) -> Result<(), Overflow> {
        self.check(bytes)?;
        self.queued += bytes.len();
        let at = usize::from(self.sent > 0 && !self.frames.is_empty());
        self.frames.insert(at, bytes.to_vec());
        Ok(())
    }

    const fn check(&self, bytes: &[u8]) -> Result<(), Overflow> {
        if bytes.len() > self.limit.saturating_sub(self.queued) {
            return Err(Overflow);
        }
        Ok(())
    }

    /// 書けるだけ書く。`write` は書けたバイト数を返す。`Done`（いまは書けない）なら残りを持ち越す。
    ///
    /// # Errors
    ///
    /// `write` が `Done` 以外の失敗を返したとき。
    pub fn pump(
        &mut self,
        mut write: impl FnMut(&[u8]) -> Result<usize, quiche::Error>,
    ) -> Result<(), quiche::Error> {
        while let Some(frame) = self.frames.front() {
            let rest = frame.get(self.sent..).unwrap_or_default();
            match write(rest) {
                Ok(0) | Err(quiche::Error::Done) => break,
                Ok(n) => {
                    let n = n.min(rest.len());
                    self.sent += n;
                    self.queued -= n;
                    if self.sent >= frame.len() {
                        drop(self.frames.pop_front());
                        self.sent = 0;
                    }
                },
                Err(e) => return Err(e),
            }
        }
        Ok(())
    }

    /// 送信待ちのバイト数。
    #[must_use]
    pub const fn len(&self) -> usize {
        self.queued
    }

    /// 送信待ちがないか。
    #[must_use]
    pub const fn is_empty(&self) -> bool {
        self.queued == 0
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn drain(outbox: &mut Outbox) -> Vec<u8> {
        let mut got = Vec::new();
        outbox
            .pump(|bytes| {
                got.extend_from_slice(bytes);
                Ok(bytes.len())
            })
            .expect("pump");
        got
    }

    #[test]
    fn priority_frame_jumps_the_queue() {
        let mut outbox = Outbox::new(1024);
        outbox.push(b"normal-1").expect("push");
        outbox.push(b"normal-2").expect("push");
        outbox.push_priority(b"member!").expect("push");
        assert_eq!(drain(&mut outbox), b"member!normal-1normal-2");
    }

    #[test]
    fn priority_waits_for_the_frame_in_flight() {
        let mut outbox = Outbox::new(1024);
        outbox.push(b"abcdef").expect("push");
        outbox.push(b"normal").expect("push");
        let mut first = Vec::new();
        let mut wrote = false;
        outbox
            .pump(|bytes| {
                if wrote {
                    return Err(quiche::Error::Done);
                }
                wrote = true;
                first.extend_from_slice(bytes.get(..2).unwrap_or_default());
                Ok(2)
            })
            .expect("pump");
        outbox.push_priority(b"member!").expect("push");
        assert_eq!(first, b"ab");
        assert_eq!(drain(&mut outbox), b"cdefmember!normal");
    }

    #[test]
    fn overflow_is_refused() {
        let mut outbox = Outbox::new(4);
        assert_eq!(outbox.push(b"12345"), Err(Overflow));
        assert_eq!(outbox.push_priority(b"12345"), Err(Overflow));
        assert!(outbox.is_empty());
    }
}
