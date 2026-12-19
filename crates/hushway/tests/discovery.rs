//! 保存先のファイル探索（設計書 6.21.5・9.9.2、Phase 13 T13-01）。
//!
//! hushway は候補の列挙とハッシュの計算だけを行い、平文の中身・会計の判断・鍵は扱わない。

#![allow(
    clippy::expect_used,
    clippy::panic,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use std::fs;
use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering};

use hushway::discovery::{HashMode, ScanError, ScanLimits, SkipReason, partial_hash, scan};

fn temp_root(name: &str) -> PathBuf {
    static NEXT: AtomicU64 = AtomicU64::new(0);
    let root = std::env::temp_dir().join(format!(
        "owl-discovery-{name}-{}-{}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed)
    ));
    let _ignored = fs::remove_dir_all(&root);
    fs::create_dir_all(&root).expect("temp root");
    root
}

const fn limits() -> ScanLimits {
    ScanLimits {
        max_entries: 100,
        max_depth: 4,
        max_file_bytes: 1024 * 1024,
    }
}

#[test]
fn enumerates_files_recursively_in_deterministic_order_with_hashes() {
    let root = temp_root("order");
    fs::create_dir_all(root.join("b")).expect("dir");
    fs::write(root.join("b/two.bin"), b"second").expect("file");
    fs::write(root.join("a.bin"), b"first").expect("file");
    fs::write(root.join("b/one.bin"), b"first").expect("file");

    let report = scan(&root, limits(), HashMode::Full).expect("scan");
    let locators: Vec<&str> = report
        .candidates
        .iter()
        .map(|c| c.locator.as_str())
        .collect();
    assert_eq!(locators, ["a.bin", "b/one.bin", "b/two.bin"]);
    assert!(!report.truncated);
    assert_eq!(report.skipped.len(), 0);
    let first = &report.candidates[0];
    assert_eq!(first.size, 5);
    // 全体のハッシュは内容そのものの SHA-256（証憑の ContentHash と同じ材料）。
    assert_eq!(
        first.full_hash,
        Some(boring::sha::sha256(b"first")),
        "full hash must be plain SHA-256 of the content"
    );
    assert_eq!(first.partial_hash, partial_hash(5, b"first", b""));
    // 同じ内容は同じハッシュ、違う内容は違うハッシュ。
    assert_eq!(report.candidates[0].full_hash, report.candidates[1].full_hash);
    assert_ne!(report.candidates[0].full_hash, report.candidates[2].full_hash);
    let _ignored = fs::remove_dir_all(&root);
}

#[test]
fn partial_mode_does_not_read_whole_file_for_full_hash() {
    let root = temp_root("partial");
    let big = vec![7_u8; 300_000];
    fs::write(root.join("big.bin"), &big).expect("file");
    let report = scan(&root, limits(), HashMode::Partial).expect("scan");
    assert_eq!(report.candidates.len(), 1);
    assert_eq!(report.candidates[0].full_hash, None);
    assert_eq!(report.candidates[0].size, 300_000);
    // 部分ハッシュは大きさと先頭・末尾だけから決まる。
    let head = &big[..65_536];
    let tail = &big[big.len() - 65_536..];
    assert_eq!(report.candidates[0].partial_hash, partial_hash(300_000, head, tail));
    let _ignored = fs::remove_dir_all(&root);
}

#[test]
fn partial_hash_distinguishes_size_and_edges() {
    assert_ne!(partial_hash(5, b"first", b""), partial_hash(6, b"first", b""));
    assert_ne!(partial_hash(5, b"first", b""), partial_hash(5, b"firsu", b""));
    assert_ne!(
        partial_hash(200_000, b"head", b"tail-a"),
        partial_hash(200_000, b"head", b"tail-b")
    );
}

#[test]
fn missing_or_file_root_is_an_error_not_an_empty_scan() {
    let root = temp_root("root");
    assert_eq!(scan(&root.join("nope"), limits(), HashMode::Full), Err(ScanError::RootMissing));
    fs::write(root.join("file.bin"), b"x").expect("file");
    assert_eq!(
        scan(&root.join("file.bin"), limits(), HashMode::Full),
        Err(ScanError::RootNotDirectory)
    );
    let _ignored = fs::remove_dir_all(&root);
}

#[test]
fn entry_and_depth_limits_truncate_instead_of_running_forever() {
    let root = temp_root("limits");
    fs::create_dir_all(root.join("d1/d2/d3")).expect("dirs");
    fs::write(root.join("d1/d2/d3/deep.bin"), b"deep").expect("file");
    fs::write(root.join("top.bin"), b"top").expect("file");
    let shallow = ScanLimits {
        max_entries: 100,
        max_depth: 1,
        max_file_bytes: 1024,
    };
    let report = scan(&root, shallow, HashMode::Partial).expect("scan");
    assert!(report.truncated);
    assert!(
        report
            .candidates
            .iter()
            .all(|c| c.locator == "top.bin")
    );
    assert!(
        report
            .skipped
            .iter()
            .any(|s| s.reason == SkipReason::TooDeep)
    );

    for i in 0..10 {
        fs::write(root.join(format!("f{i}.bin")), b"x").expect("file");
    }
    let few = ScanLimits {
        max_entries: 3,
        max_depth: 4,
        max_file_bytes: 1024,
    };
    let report = scan(&root, few, HashMode::Partial).expect("scan");
    assert!(report.truncated);
    assert!(report.candidates.len() <= 3);
    let _ignored = fs::remove_dir_all(&root);
}

#[test]
fn oversized_files_are_listed_without_full_hash() {
    let root = temp_root("oversized");
    fs::write(root.join("big.bin"), vec![1_u8; 5000]).expect("file");
    let small = ScanLimits {
        max_entries: 10,
        max_depth: 2,
        max_file_bytes: 100,
    };
    let report = scan(&root, small, HashMode::Full).expect("scan");
    assert_eq!(report.candidates.len(), 1);
    assert_eq!(report.candidates[0].size, 5000);
    assert_eq!(report.candidates[0].full_hash, None);
    let _ignored = fs::remove_dir_all(&root);
}

#[test]
fn invalid_limits_are_rejected() {
    let root = temp_root("invalid");
    for bad in [
        ScanLimits {
            max_entries: 0,
            max_depth: 1,
            max_file_bytes: 1,
        },
        ScanLimits {
            max_entries: 1,
            max_depth: 0,
            max_file_bytes: 1,
        },
        ScanLimits {
            max_entries: 1,
            max_depth: 1,
            max_file_bytes: 0,
        },
        ScanLimits {
            max_entries: usize::MAX,
            max_depth: 1,
            max_file_bytes: 1,
        },
    ] {
        assert_eq!(scan(&root, bad, HashMode::Partial), Err(ScanError::InvalidLimits));
    }
    let _ignored = fs::remove_dir_all(&root);
}

#[cfg(unix)]
#[test]
fn symlinks_are_not_followed() {
    let root = temp_root("symlink");
    let outside = temp_root("outside");
    fs::write(outside.join("secret.bin"), b"secret").expect("file");
    std::os::unix::fs::symlink(outside.join("secret.bin"), root.join("link.bin")).expect("symlink");
    std::os::unix::fs::symlink(&outside, root.join("linkdir")).expect("symlink");
    fs::write(root.join("real.bin"), b"real").expect("file");
    let report = scan(&root, limits(), HashMode::Full).expect("scan");
    let locators: Vec<&str> = report
        .candidates
        .iter()
        .map(|c| c.locator.as_str())
        .collect();
    assert_eq!(locators, ["real.bin"]);
    assert_eq!(
        report
            .skipped
            .iter()
            .filter(|s| s.reason == SkipReason::Symlink)
            .count(),
        2
    );
    let _ignored = fs::remove_dir_all(&root);
    let _ignored = fs::remove_dir_all(&outside);
}

#[test]
fn empty_directory_scans_to_no_candidates() {
    let root = temp_root("empty");
    let report = scan(&root, limits(), HashMode::Full).expect("scan");
    assert_eq!(report.candidates.len(), 0);
    assert!(!report.truncated);
    let _ignored = fs::remove_dir_all(&root);
}
