//! 保存先のファイル探索（設計書 6.21.5・9.9.2、Phase 13 T13-01）。
//!
//! owl の指示で保存先（ローカル・外付け・OS がマウントした NAS）のフォルダを走査し、
//! 候補の場所・大きさ・ハッシュだけを返す。平文の中身は IPC に流さず、会計・法定保存の
//! 判断（候補の絞り込みと同一性の確定）は owl が行う。鍵は受け取らない。
//!
//! 安全側の約束：
//! - シンボリックリンクは辿らない（保存先の外へ出ない）。特殊ファイルも読まない。
//! - 件数・深さ・全体ハッシュを読む大きさに上限を持ち、上限に達したら
//!   `truncated` を立てて打ち切る（黙って全部見たことにしない）。
//! - 読めない項目は理由付きで飛ばし、走査全体は失敗させない。
//!   ただし根そのものが無い・フォルダでない場合は失敗として返す
//!   （空の走査と取り違えると、原本が消えたように見えるため）。

use std::fs;
use std::io::{self, Read, Seek, SeekFrom};
use std::path::{Path, PathBuf};

/// 部分ハッシュで読む先頭・末尾の大きさ。
pub const PARTIAL_EDGE: u64 = 65_536;
/// 受け付ける件数の上限（IPC のメッセージ長とメモリを守る）。
pub const MAX_ENTRIES: usize = 100_000;
/// 受け付ける深さの上限。
pub const MAX_DEPTH: usize = 32;
/// 全体ハッシュで読む大きさの上限（16 GiB）。
pub const MAX_FILE_BYTES: u64 = 16 * 1024 * 1024 * 1024;

/// ハッシュの読み方。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HashMode {
    /// 大きさと先頭・末尾だけを読む（候補の絞り込み用）。
    Partial,
    /// 全体も読んで SHA-256 を計算する（同一性の確定用）。
    Full,
}

/// 走査の上限。0 や上限超えは受け付けない。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ScanLimits {
    /// 候補として返す件数の上限。
    pub max_entries: usize,
    /// 根からの深さの上限（根の直下が 1）。
    pub max_depth: usize,
    /// 全体ハッシュを読むファイルの大きさの上限。これを超える候補は
    /// 部分ハッシュだけを返す。
    pub max_file_bytes: u64,
}

impl ScanLimits {
    /// 既定の上限。
    #[must_use]
    pub const fn defaults() -> Self {
        Self {
            max_entries: 10_000,
            max_depth: 8,
            max_file_bytes: 512 * 1024 * 1024,
        }
    }

    const fn valid(self) -> bool {
        self.max_entries >= 1
            && self.max_entries <= MAX_ENTRIES
            && self.max_depth >= 1
            && self.max_depth <= MAX_DEPTH
            && self.max_file_bytes >= 1
            && self.max_file_bytes <= MAX_FILE_BYTES
    }
}

/// 見つけた候補。場所は根からの相対パス（`/` 区切り）。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Candidate {
    /// 根からの相対パス。
    pub locator: String,
    /// 大きさ（バイト）。
    pub size: u64,
    /// 部分ハッシュ（大きさと先頭・末尾）。
    pub partial_hash: [u8; 32],
    /// 全体の SHA-256。読んでいない場合は `None`。
    pub full_hash: Option<[u8; 32]>,
}

/// 項目を飛ばした理由。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SkipReason {
    /// シンボリックリンク（辿らない）。
    Symlink,
    /// 通常ファイルでもフォルダでもない。
    SpecialFile,
    /// 読めなかった（権限・消えた・大きさが変わった等）。
    Unreadable,
    /// 深さの上限を超えた。
    TooDeep,
    /// 名前が UTF-8 でない（場所として返せない）。
    NonUtf8Name,
}

/// 飛ばした項目。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Skipped {
    /// 根からの相対パス（名前が読めない場合は空）。
    pub locator: String,
    /// 理由。
    pub reason: SkipReason,
}

/// 走査の結果。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ScanReport {
    /// 候補（場所の順）。
    pub candidates: Vec<Candidate>,
    /// 飛ばした項目。
    pub skipped: Vec<Skipped>,
    /// 上限に達して打ち切ったか。真のとき候補は全体ではない。
    pub truncated: bool,
}

/// 走査そのものの失敗。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScanError {
    /// 根が存在しない（マウントされていない等）。空の走査とは区別する。
    RootMissing,
    /// 根がフォルダでない。
    RootNotDirectory,
    /// 根を読めない（権限等）。
    RootUnreadable,
    /// 上限の値が範囲外。
    InvalidLimits,
}

/// 部分ハッシュ。大きさと先頭・末尾だけから決まり、同一性の確定には使わない
/// （設計書 6.21.5）。`head` は先頭最大 [`PARTIAL_EDGE`] バイト、
/// `tail` は大きさが `2 * PARTIAL_EDGE` を超えるときの末尾 [`PARTIAL_EDGE`] バイト。
#[must_use]
pub fn partial_hash(size: u64, head: &[u8], tail: &[u8]) -> [u8; 32] {
    let mut material = Vec::with_capacity(24 + head.len() + tail.len());
    material.extend_from_slice(b"owl/partial-hash/1");
    material.extend_from_slice(&size.to_be_bytes());
    material.extend_from_slice(head);
    material.extend_from_slice(tail);
    boring::sha::sha256(&material)
}

/// 保存先のフォルダを走査する。
///
/// # Errors
///
/// 根が無い・フォルダでない・読めない場合と、上限が範囲外の場合。
pub fn scan(root: &Path, limits: ScanLimits, mode: HashMode) -> Result<ScanReport, ScanError> {
    if !limits.valid() {
        return Err(ScanError::InvalidLimits);
    }
    let metadata = fs::symlink_metadata(root).map_err(|e| match e.kind() {
        io::ErrorKind::NotFound => ScanError::RootMissing,
        _ => ScanError::RootUnreadable,
    })?;
    if metadata.file_type().is_symlink() || !metadata.is_dir() {
        return Err(ScanError::RootNotDirectory);
    }
    // 根自体が読めることを先に確かめる（空と権限不足を取り違えない）。
    drop(fs::read_dir(root).map_err(|_| ScanError::RootUnreadable)?);
    let mut report = ScanReport {
        candidates: Vec::new(),
        skipped: Vec::new(),
        truncated: false,
    };
    walk(root, Path::new(""), 1, limits, mode, &mut report);
    report
        .candidates
        .sort_by(|a, b| a.locator.cmp(&b.locator));
    report
        .skipped
        .sort_by(|a, b| a.locator.cmp(&b.locator));
    Ok(report)
}

fn walk(
    dir: &Path,
    prefix: &Path,
    depth: usize,
    limits: ScanLimits,
    mode: HashMode,
    report: &mut ScanReport,
) {
    let Ok(entries) = fs::read_dir(dir) else {
        report.skipped.push(Skipped {
            locator: locator_text(prefix),
            reason: SkipReason::Unreadable,
        });
        return;
    };
    let mut paths: Vec<PathBuf> = entries
        .filter_map(Result::ok)
        .map(|e| e.path())
        .collect();
    paths.sort();
    for path in paths {
        if report.candidates.len() >= limits.max_entries {
            report.truncated = true;
            return;
        }
        let Some(name) = path
            .file_name()
            .and_then(|n| n.to_str())
            .map(str::to_owned)
        else {
            report.skipped.push(Skipped {
                locator: locator_text(prefix),
                reason: SkipReason::NonUtf8Name,
            });
            continue;
        };
        let relative = prefix.join(&name);
        let locator = locator_text(&relative);
        let Ok(metadata) = fs::symlink_metadata(&path) else {
            report
                .skipped
                .push(Skipped { locator, reason: SkipReason::Unreadable });
            continue;
        };
        let kind = metadata.file_type();
        if kind.is_symlink() {
            report
                .skipped
                .push(Skipped { locator, reason: SkipReason::Symlink });
        } else if kind.is_dir() {
            if depth >= limits.max_depth {
                report.truncated = true;
                report
                    .skipped
                    .push(Skipped { locator, reason: SkipReason::TooDeep });
            } else {
                walk(&path, &relative, depth + 1, limits, mode, report);
            }
        } else if kind.is_file() {
            match hash_file(&path, metadata.len(), limits, mode) {
                Some(candidate) => report.candidates.push(Candidate {
                    locator,
                    size: metadata.len(),
                    partial_hash: candidate.0,
                    full_hash: candidate.1,
                }),
                None => {
                    report
                        .skipped
                        .push(Skipped { locator, reason: SkipReason::Unreadable });
                },
            }
        } else {
            report
                .skipped
                .push(Skipped { locator, reason: SkipReason::SpecialFile });
        }
    }
}

fn locator_text(path: &Path) -> String {
    path.components()
        .filter_map(|c| c.as_os_str().to_str())
        .collect::<Vec<_>>()
        .join("/")
}

/// 部分ハッシュと（求められ、大きさが上限内なら）全体のハッシュを読む。
/// 読んでいる間に大きさが変わったら `None`（中途半端なハッシュを返さない）。
fn hash_file(
    path: &Path,
    size: u64,
    limits: ScanLimits,
    mode: HashMode,
) -> Option<([u8; 32], Option<[u8; 32]>)> {
    let mut file = fs::File::open(path).ok()?;
    let head_len = usize::try_from(size.min(PARTIAL_EDGE)).ok()?;
    let mut head = vec![0_u8; head_len];
    file.read_exact(&mut head).ok()?;
    let tail = if size > 2 * PARTIAL_EDGE {
        let _at = file
            .seek(SeekFrom::Start(size - PARTIAL_EDGE))
            .ok()?;
        let mut tail = vec![0_u8; usize::try_from(PARTIAL_EDGE).ok()?];
        file.read_exact(&mut tail).ok()?;
        tail
    } else {
        Vec::new()
    };
    let partial = partial_hash(size, &head, &tail);
    let full = match mode {
        HashMode::Partial => None,
        HashMode::Full if size > limits.max_file_bytes => None,
        HashMode::Full => Some(full_hash(&mut file, size)?),
    };
    // 読み終わった時点で大きさが変わっていたら捨てる。
    if file.metadata().ok()?.len() != size {
        return None;
    }
    Some((partial, full))
}

fn full_hash(file: &mut fs::File, size: u64) -> Option<[u8; 32]> {
    let _at = file.seek(SeekFrom::Start(0)).ok()?;
    let mut hasher = boring::sha::Sha256::new();
    let mut remaining = size;
    let mut buffer = vec![0_u8; 65_536];
    while remaining > 0 {
        let want = usize::try_from(remaining.min(u64::try_from(buffer.len()).ok()?)).ok()?;
        let read = file.read(buffer.get_mut(..want)?).ok()?;
        if read == 0 {
            return None;
        }
        hasher.update(buffer.get(..read)?);
        remaining -= u64::try_from(read).ok()?;
    }
    Some(hasher.finish())
}
