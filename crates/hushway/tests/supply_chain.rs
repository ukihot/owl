//! 依存の下限（NFR-SEC-015、設計書 12.3）：quiche は 0.29.3 以上（CVE-2026-11941・12707・12523）。
//! 実際に使う版は `Cargo.lock` で決まるので、`Cargo.lock` を読んで確かめる。

const FLOOR: (u64, u64, u64) = (0, 29, 3);

/// `x.y.z`（プレリリースの接尾辞は下限の判定で不利に扱う）。
fn parse(version: &str) -> Option<((u64, u64, u64), bool)> {
    let (core, pre) = version
        .split_once('-')
        .map_or((version, false), |(c, _)| (c, true));
    let mut parts = core.split('.').map(str::parse::<u64>);
    let triple = (parts.next()?.ok()?, parts.next()?.ok()?, parts.next()?.ok()?);
    parts.next().is_none().then_some((triple, pre))
}

/// 下限以上か。下限と同じ版のプレリリースは下限に満たないとする。読めない版も満たさないとする。
fn meets_floor(version: &str) -> bool {
    parse(version).is_some_and(|(triple, pre)| triple > FLOOR || (triple == FLOOR && !pre))
}

/// `Cargo.lock` に記録された、ある名前のパッケージの版（複数あればすべて）。
fn locked_versions(lock: &str, name: &str) -> Vec<String> {
    let needle = format!("name = \"{name}\"");
    let lines: Vec<&str> = lock.lines().collect();
    lines
        .windows(2)
        .filter_map(|pair| match pair {
            [first, second] if first.trim() == needle => second.trim().strip_prefix("version = \""),
            _ => None,
        })
        .filter_map(|rest| rest.strip_suffix('"'))
        .map(str::to_owned)
        .collect()
}

#[test]
fn nfr_sec_015_the_floor_rejects_vulnerable_versions() {
    for vulnerable in ["0.29.2", "0.29.0", "0.28.9", "0.29.3-rc.1", "0.29", "junk", ""] {
        assert!(!meets_floor(vulnerable), "{vulnerable} must be rejected");
    }
    for fixed in ["0.29.3", "0.29.4", "0.30.1", "1.0.0"] {
        assert!(meets_floor(fixed), "{fixed} must be accepted");
    }
}

#[test]
fn nfr_sec_015_every_locked_quiche_meets_the_floor() -> Result<(), Box<dyn std::error::Error>> {
    let lock = std::fs::read_to_string(concat!(env!("CARGO_MANIFEST_DIR"), "/../Cargo.lock"))?;
    let versions = locked_versions(&lock, "quiche");
    assert!(!versions.is_empty(), "quiche must be locked");
    for version in &versions {
        assert!(meets_floor(version), "quiche {version} is below 0.29.3");
    }
    Ok(())
}

#[test]
fn reads_every_locked_version_of_a_package() {
    let lock = "[[package]]\nname = \"quiche\"\nversion = \"0.29.2\"\n\n\
                [[package]]\nname = \"quiche\"\nversion = \"0.30.1\"\n\n\
                [[package]]\nname = \"tokio-quiche\"\nversion = \"0.23.0\"\n";
    assert_eq!(locked_versions(lock, "quiche"), ["0.29.2", "0.30.1"]);
}
