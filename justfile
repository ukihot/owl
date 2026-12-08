# owl（Haskell）と hushway（Rust）をまとめてビルド・テスト・検査する（CLAUDE.md 2）。

set windows-shell := ["pwsh", "-NoLogo", "-NoProfile", "-Command"]

cargo_manifest := "crates/Cargo.toml"

# owl が起動する hushway（開発中はビルドしたものを使う）
export OWL_HUSHWAY := justfile_directory() / "crates" / "target" / "debug" / ("hushway" + if os() == "windows" { ".exe" } else { "" })

# hushway を先にビルドする（owl の結合テストが起動する）
build:
    cargo build --locked --manifest-path {{cargo_manifest}} -p hushway
    cabal build all

test: build
    cargo nextest run --locked --manifest-path {{cargo_manifest}}
    cargo test --doc --locked --manifest-path {{cargo_manifest}}
    cabal test

lint:
    cargo fmt --manifest-path {{cargo_manifest}} --check
    cargo clippy --manifest-path {{cargo_manifest}} --all-targets --locked -- -D warnings
    cargo audit --file crates/Cargo.lock
    fourmolu --mode check src test app bench

# 実行時間と割り当て量の計測（CLAUDE.md 8 の REFACTOR）。各ベンチは 30 秒で打ち切る
bench_run := "cabal bench owl-bench -v0 --benchmark-options="

bench:
    {{bench_run}}"--timeout 30"

# GREEN の時点の計測を保存する
bench-save:
    {{bench_run}}"--timeout 30 --csv bench/green.csv"

# REFACTOR 後に GREEN と比べる：実行時間が 20% 以上遅い、または割り当て量が 5% 以上多いと失敗する
bench-compare:
    {{bench_run}}"--timeout 30 --baseline bench/green.csv --fail-if-slower 20 --csv bench/refactor.csv"
    python bench/compare.py bench/green.csv bench/refactor.csv 5

# CI と同じ検査（ベンチは比較せず、すべて動くことを確かめる）
ci: lint test bench

# owl を起動する（引数はそのまま渡す。例：just run --dial 192.168.1.20:4433 books）
run *args: build
    cabal run owl -- {{args}}
