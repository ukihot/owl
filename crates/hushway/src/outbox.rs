//! ストリームごとの送信待ちの列。
//!
//! QUIC の流量制御でストリームに一度に書けなかったときは、残りを順に溜めて書けるようになったら続きを送る。
//! 相手が読まずに溜まり続ける量には上限を置き、超えたら呼び出し側が接続を切る。

/// 上限を超えた。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Overflow;

/// 一つのストリームの送信待ち。
#[derive(Debug)]
pub struct Outbox {
    queued: Vec<u8>,
    limit: usize,
}

impl Outbox {
    /// 溜められる上限のバイト数を決めて作る。
    #[must_use]
    pub const fn new(limit: usize) -> Self {
        Self { queued: Vec::new(), limit }
    }

    /// 末尾に足す。上限を超えるなら何も足さずに [`Overflow`]。
    ///
    /// # Errors
    ///
    /// 溜まっている量と合わせて上限を超えるとき。
    pub fn push(&mut self, bytes: &[u8]) -> Result<(), Overflow> {
        if bytes.len() > self.limit.saturating_sub(self.queued.len()) {
            return Err(Overflow);
        }
        self.queued.extend_from_slice(bytes);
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
        while !self.queued.is_empty() {
            match write(&self.queued) {
                Ok(0) | Err(quiche::Error::Done) => break,
                Ok(n) => drop(self.queued.drain(..n.min(self.queued.len()))),
                Err(e) => return Err(e),
            }
        }
        Ok(())
    }

    /// 送信待ちのバイト数。
    #[must_use]
    pub const fn len(&self) -> usize {
        self.queued.len()
    }

    /// 送信待ちがないか。
    #[must_use]
    pub const fn is_empty(&self) -> bool {
        self.queued.is_empty()
    }
}
