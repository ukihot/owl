# owl（Haskell）と hushway・shittaka（Rust）をまとめてビルド・テスト・検査する（CLAUDE.md 2）。

set windows-shell := ["pwsh", "-NoLogo", "-NoProfile", "-Command"]

cargo_manifest := "crates/Cargo.toml"
python := if os() == "windows" { "python" } else { "python3" }

# owl が起動する hushway・shittaka（開発中はビルドしたものを使う）
export OWL_HUSHWAY := justfile_directory() / "crates" / "target" / "debug" / ("hushway" + if os() == "windows" { ".exe" } else { "" })
export OWL_SHITTAKA := justfile_directory() / "crates" / "target" / "debug" / ("shittaka" + if os() == "windows" { ".exe" } else { "" })

# 検査のスクリプトの日本語の出力を、Windows でも UTF-8 にする
export PYTHONUTF8 := "1"

# hushway・shittaka を先にビルドする（owl の結合テストが起動する）
build:
    cargo build --locked --manifest-path {{cargo_manifest}} -p hushway -p shittaka
    cabal build all

test: build
    cargo nextest run --locked --manifest-path {{cargo_manifest}}
    cargo test --doc --locked --manifest-path {{cargo_manifest}}
    cabal test

# Git のない PATH で owl のテストを実行する（設計書 13.13）
test-without-git: build
    {{python}} ci/without_git.py

lint:
    cargo fmt --manifest-path {{cargo_manifest}} --check
    cargo clippy --manifest-path {{cargo_manifest}} --all-targets --locked -- -D warnings
    {{python}} ci/cargo_audit.py
    {{python}} ci/advisories.py
    {{python}} ci/requirements.py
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
    {{python}} bench/compare.py bench/green.csv bench/refactor.csv 5

# CI と同じ検査（ベンチは比較せず、すべて動くことを確かめる）
ci: lint test test-without-git bench

# owl を起動する（引数はそのまま渡す。例：just run --dial 192.168.1.20:4433 books）
run *args: build
    cabal run owl -- {{args}}

# 配布用に owl・hushway・shittaka を dist/ へ同じフォルダで集める（単体では explore・同期が使えない）
dist:
    cargo build --locked --release --manifest-path {{cargo_manifest}} -p hushway -p shittaka
    cabal build exe:owl
    {{python}} ci/dist.py
