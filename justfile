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
    fourmolu --mode check src test app

# owl を起動する（引数はそのまま渡す。例：just run --dial 192.168.1.20:4433 books）
run *args: build
    cabal run owl -- {{args}}
