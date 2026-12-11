# 3. アーキテクチャ

## 3.1. プロセス構成

```
owl（Haskell）                 会計・税務・法定保存の判断、受信データの検証と正本への昇格、暗号鍵の管理
  owl <コマンド>               CLI。コマンドごとに起動し、正本へ直接書く
  owl serve                    同期の間だけ常駐する。hushway を子プロセスとして起動する
    ⇅ IPC（Protocol Buffers・版付き。Unix Domain Socket／Windows Named Pipe。同じ利用者・起動した子プロセスに限定）
hushway（Rust）     QUIC（quiche・ALPN owl/1）・mDNS・Gossip・Anti-Entropy・転送・帯域制御、ファイル探索
```

- Rust のプロセスには、平文の会計データ・証憑、データを復号できる鍵、端末の身元を表す鍵を渡さない。例外は通信路専用の使い捨ての TLS 鍵だけである（NFR-SEC-011）。
- Rust のプロセスに会計・税務・法定保存の判断を実装しない。Rust のプロセスが止まっても記帳を続けられる（FR-DST-002）。
- 詳細は 9.9（プロセスと IPC）、9.10（P2P 通信）、9.11（同期）。

## 3.2. レイヤ構成（Haskell）

```
┌──────────────────────────────────────────────────────────────┐
│ Interface (CLI・TUI)     引数解析・入力欄・表示・終了コード         │
│   Interface.*                                              │
└──────────┬──────────────────────────────────┬────────────────┘
           │                                  │
┌──────────▼───────────────────┐ ┌────────────▼───────────────┐
│ Application（書き込み側の入口） │ │ Query（読み取り側の入口と      │
│   Application.Command.*   │ │ 読み取りモデル）               │
│   Application.Port.*      │ │   Query.*               │
│ 状態 → 解決 → decide → Tx    │ │ 射影・検索・集計・説明          │
└──────┬───────────────┬───────┘ └──────┬──────────────────────┘
       │               │                │
┌──────▼───────────────┴────┐  ┌────────▼─────────────────────────┐
│ Domain（純粋）              │◄─┤ Infrastructure（IO）                │
│   Domain.*             │  │   Infrastructure.*            │
│ 集約・decide・applyEvent・  │  │ Canonical Store・暗号と鍵・         │
│ ドメインサービス・規則の評価  │  │ Storage Provider・IPC・索引・       │
│                            │  │ 乱数・時計                           │
└────────────────────────────┘  └───────────────────────────────────┘
```

依存規則：

- Command と Query の入口（ハンドラ）はどちらも Domain の外にある。Command 側の業務判断はドメイン層だけが担う。ハンドラは受け取った状態でリクエストを解決し、ドメインの判断を一つの Tx（イベント列と新しい状態）にまとめて返すだけで、業務規則も IO も持たない。
- Domain は他のどの層も import しない。IO・例外・ファイル・ネットワーク・プロセス・時計・乱数・SQLite・Git を持たない。必要な値（現在時刻、生成した ID、法令の規則、保存先の確認結果）は引数で受け取る。
- 書き込み側は読み取りモデルに依存しない。読み取りモデルは書き込み側のイベントにだけ依存する。
- Infrastructure は Domain の型（イベント・識別子）を符号化・復号するために Domain を参照する。
- Interface は Application と Query を呼び、結果を表示に変換する。Infrastructure のうち Interface が使うのは IO の外殻 `Infrastructure.OpenBook` だけで、保存データへのアクセス（`Store.*`）を直接使わない。

永続化について（Functional Core, Imperative Shell）：Domain・Application・Query は永続化を知らない。状態を引数で受け取り、結果（イベント列と新しい状態、読み取りモデル）を値で返す。読込と追記は外殻 `Infrastructure.OpenBook` が一度ずつ行い、保存データへのアクセスは `Infrastructure.Store.*`（DAO に相当）だけが行う。

```
Interface ──▶ OpenBook（IO の外殻）
                ├─ Store.Tx.loadBook        読込・復号・検証・再生（IO）
                ├─ Application のユースケース  状態 → Either AppError (Committed r)（純粋）
                └─ Store.Tx.appendTx        確定した Tx の原子的な追記（IO。末端の不一致なら拒否）
```

- Canonical Store の実装は一つなので、Application と Infrastructure の間にリポジトリのような抽象ポート（型クラス・関数のレコード）を置かない（D6）。内側の層に永続化の能力を持たせないことで、依存関係を逆転させる以前に、依存関係そのものを作らない。
- 複数の実装を持つものだけを関数のレコードにする（Storage Provider のアダプタ、9.12.1）。
- 純粋にしただけでは、読込から追記までの排他・原子性・同時更新は解決しない。これは外殻と `Store.*` の責務で、ロック・判断に使った末端の照合（E-STO-002）・一時ファイルからの名前の変更で守る（9.5）。
- 命名：`Store.*` の IO の関数は `load*`（読込）・`append*`（正本への追記）・`save*`（端末ごとのファイルの上書き）とし、内側の層の `find*`（受け取った状態の中の検索）と区別する。`*Repository` は同期の単位（帳簿）を指す語なので、永続化の名前に使わない。

## 3.3. 処理の流れ

更新コマンド：

```
owl <cmd>
  → 引数解析・リクエスト DTO の作成（Interface → Application.Port）
  → 短縮 ID の解決（Port.Resolve。曖昧なら拒否）
  → ロック取得（Infrastructure）
  → 状態の読込：キャッシュ＋未反映の Tx の復号・署名検証・再生（Infrastructure → Domain）
  → decide : … -> Command -> State -> Either [Error] [Event]（Domain）
  → --dry-run なら：影響確認を表示して終了（10.2）
  → Tx の作成・署名・暗号化・原子的な追加・Manifest の更新（Infrastructure、9.5）
  → ロック解放 → レスポンス DTO → 表示（Interface）
```

照会コマンド：

```
owl <query>
  → 読込・検証・再生（--at の指定時は指定した Tx の祖先だけ）
  → 射影・照会関数（Query、純粋）
  → 表示（根拠と、法令の規則の確認状態を必ず添える）
```

照会コマンドはロックを取得しない。書込は「一時ファイル → 名前の変更」で行うため、読込側が書きかけの Tx を読むことはない（9.5）。

## 3.4. モジュール構成

モノレポに Haskell の cabal パッケージと Rust の Cargo workspace（`crates/`）を置き、justfile でまとめる（`just build` / `just test` / `just lint` が cabal と cargo の両方を実行する）。

```
owl.cabal  cabal.project  cabal.project.freeze  fourmolu.yaml
justfile                          -- Phase 7 から
proto/owl/ipc/v1/*.proto          -- IPC の定義（Haskell と Rust で共有）
rules/jp/*.toml                   -- 法令の規則のデータ（6.19）
app/Main.hs
src/
  Interface/                      -- CLI：引数解析・表示・文言（en, ja）・終了コード・実行時例外の最上位捕捉
    Controller/<コンテキスト>/<ユースケース>.hs  -- TUI の入力欄 → リクエスト DTO → ユースケース（11.7）
    Controller/Form.hs                          -- 入力欄の読み取りの共通部分
    Presenter/<コンテキスト>/<ユースケース>.hs   -- レスポンス DTO・読み取りモデル → 表示用の値
    Presenter/{Notice,Failure}.hs               -- 知らせと失敗の表示の共通部分
    View/<コンテキスト>/<画面>.hs                -- 表示用の値 → Brick の部品
    View/{Name,Theme,Notice,Form}.hs            -- 部品の共通部分
    Tui.hs  Preferences.hs                      -- 画面の状態・キー操作、端末ごとの利用者設定
  Application/
    Command/<コンテキスト>/<ユースケース>.hs   -- ユースケースごとに 1 モジュール
    Command/{Env,Error,Run}.hs                 -- 共通部分
    Port/<コンテキスト>/<ユースケース>.hs      -- リクエスト DTO・レスポンス DTO
    Port/Resolve/{Error,Value,Reference,Input}.hs
  Query/                          -- 読み取りモデル（*View・*Explanation）。検索・集計・税務調査向けの出力の一覧
  Domain/
    Shared/                       -- Money Id IdResolution Actor Reason Ref Check Validation DateRange ContentHash
    Book/ Period/ Ledger/ Clearing/   -- Book に Account と Subaccount を含む
    Evidence  Ingestion  Fact  Policy  Decision  Correction  Reconciliation  Closing  Reporting  Asset
    Master/                       -- Office・Counterparty・JournalTemplate（6.23）
    Change/                       -- 会計上の変更区分・評価判断・報告版（6.17）
    Book/{Settings,State,Replay,Command,Context,Reporting}.hs   -- 帳簿の集約（設定・状態・Tx の再生・コマンド・各集約への文脈・報告）
    Taxpayer/{Profile,Method}.hs  LegalRule/  Tax.hs            -- 6.18・6.19・6.16
    Preservation/{Classification,Retention,Obligation,Measure,Practice,Compliance}.hs   -- 6.20
    Storage/{Provider,Location}.hs  Redaction.hs  Membership/   -- 6.21・9.15・6.22
    Actor/{Registry,Approval}.hs  -- 利用者・パスキー・承認の検証（hasskey の純粋な検証を使う）（6.25）
    Event.hs                      -- DomainEvent（各コンテキストのイベントの和）
  Infrastructure/
    OpenBook.hs                   -- IO の外殻：帳簿の読込・時計と識別子の供給・確定した Tx の追記（10.3）
    Store/                        -- 保存データへのアクセス（DAO に相当）。Tx.hs（Tx ファイルの追記と読込・ロック・fsync・rename）、
                                  --   Manifest.hs・Object.hs（Envelope・保存オブジェクト）（9.2〜9.6）
    Codec.hs                      -- 正規化 JSON の符号化・復号・アップキャスト（9.2.3, 9.7）
    Crypto/                       -- AEAD・署名・鍵の包装・KeyStore（OS の資格情報ストア）（9.8）
    Passkey.hs                    -- hasskey による本人確認の IO（QR・BLE・規格の中継サービス）（6.25.10）
    Ipc/                          -- hushway との IPC（9.9）
    Sync/                         -- owl serve：Quarantine・昇格・統合の実行（9.11）
    Storage/                      -- Storage Provider のアダプタ（9.12）
    Index/                        -- 状態キャッシュ・SQLite の索引（9.13）
    Backup.hs  Migration.hs  -- 9.14, 9.16
    RuleData.hs                   -- 同梱の法令の規則のデータ（rules/jp/*.toml）の読込（6.19.1）
    Csv.hs  Config.hs  IdGen.hs  Clock.hs
test/
  Main.hs                         -- 標準出力を UTF-8 に固定
  Owl/Domain/...  Owl/Application/Command/<コンテキスト>/<ユースケース>Spec.hs
  Owl/Query/...  Owl/Infrastructure/...  Support/...
crates/                           -- Rust の Cargo workspace
  rust-toolchain.toml  Cargo.toml  Cargo.lock  rustfmt.toml  clippy.toml
  hushway/                        -- Peer 同士の QUIC の専用通信路：Full Mesh・Gossip・Anti-Entropy・転送・mDNS
  owl-ipc/                        -- prost による IPC の型（Phase 7）
```

命名上の注意：経済的事実（Business Event）と、永続化の単位であるドメインイベント（DomainEvent）を混同しないため、経済的事実のコンテキストを `Fact`、型を `BusinessEvent` と呼ぶ。

## 3.5. 依存ライブラリ

NFR-MNT-006 に従い、以下に限定する。Haskell 側はネットワーク通信を行うライブラリを含めない（P1 の S3 互換の保存先を除く。NFR-SEC-001：利用者が登録した保存先以外へ送信しない）。

**Haskell**

| ライブラリ | 用途 | 使用層 |
| --- | --- | --- |
| base, containers, text, time, bytestring | 基本型 | 全層 |
| uuid-types | UUID の表現と解析 | 全層 |
| aeson | 正規化 JSON の符号化（9.2.3） | Infrastructure |
| cryptohash-sha256 → crypton | ハッシュ。Phase 6 で crypton（AEAD・Ed25519・X25519・HKDF・Argon2）に寄せる（9.8.1） | Infrastructure |
| entropy | UUIDv7 の乱数部・nonce | Infrastructure |
| directory, filepath, process | ファイル操作、プロセス（hushway の起動） | Infrastructure |
| unix（POSIX）／Win32（Windows） | ディスクへの同期、IPC の接続元の確認、OS の資格情報ストア | Infrastructure |
| proto-lens（候補） | IPC の Protocol Buffers（Phase 7 で確定） | Infrastructure |
| SQLite のバインディング（暗号化に対応するもの。Phase 4 で確定） | 検索用の索引（9.13.2） | Infrastructure |
| toml-parser | TOML の読込（DEC-004）・法令の規則のデータ | Infrastructure |
| binary | 状態キャッシュの直列化 | Infrastructure |
| cassava | CSV の字句解析 | Infrastructure |
| mtl, safe-exceptions | `ExceptT`、同期・非同期例外の区別と `bracket` | Application, Infrastructure, Interface |
| optparse-applicative | CLI の引数解析 | Interface |
| hspec, QuickCheck, temporary | テスト | test |

**Rust**（`crates/`。ツールチェーンは `rust-toolchain.toml` で 1.100.1、依存は `Cargo.lock` で固定）

| クレート | 用途 |
| --- | --- |
| quiche（**0.29.3 以上**。0.29.2 以下は CVE-2026-11941・12707・12523 により不可。現在は 0.30.1） | Raw QUIC |
| boring（quiche が使う版と同じ） | 使い捨ての証明書の作成と TLS Exporter の取出し（公開 API だけ） |
| zeroize | Exporter の値をメモリから消す |
| prost | IPC の Protocol Buffers |
| mDNS のクレート（Phase 7 で選定） | Peer の発見 |
| tokio | 非同期 I/O。quiche は hushway が 1 つの UDP ソケットの上で直接駆動し、受け取ったデータグラムを宛先の接続 ID で振り分ける。tokio-quiche は使わない（依存が 300 を超え、保守の終わったクレートを含むため。供給網を小さく保つ） |
| proptest | テスト（性質テスト） |

- 静的検査を厳しく強制する：`unsafe_code` は `forbid`。clippy の `all`・`pedantic`・`nursery`・`cargo` を `deny` とし、本体では `unwrap`・`expect`・`panic`・添字・`as` の変換・標準出力への出力を禁止する（テストでは許す）。`cargo fmt --check` と `cargo clippy --all-targets -- -D warnings` が通らなければ CI を止める。
- 速度：release は `lto = "fat"`・`codegen-units = 1`・`opt-level = 3`。速さのために安全性の検査・`unsafe` を足さない。
- quiche の下限を `Cargo.toml` と CI で検査し、CI で `cargo audit` を実行する。既知の脆弱性があればリリースを止める。例外にする場合は責任者・理由・期限・代替策を記録する（NFR-SEC-015）。
- 外部ツール（Git など）に依存しない（DEC-024）。

## 3.6. エラー処理

業務上の失敗とプログラム自体の異常を同じ型に入れない。失敗を三つに分類し、層ごとに表現を固定する。

| 分類 | 例 | 表現 | 発生する層 | 処理方針 |
| --- | --- | --- | --- | --- |
| `DomainError` | 貸借不一致、締め済み期間への転記、過剰消込、保存義務の残る所在の削除、法令の規則の欠落による判定不能 | ADT ＋ `Either`／複数の違反は `Validation` で集める | Domain | 利用者に原因と修正方法を示す（5.7） |
| `InfrastructureError` | ロック、読書き、容量不足、形式の版、復号・署名の失敗、鍵の保管、保存先、IPC、ネットワーク | ADT（Infrastructure で例外から変換） | Infrastructure | 帳簿を変更せず中断し、復旧方法を示す。ネットワーク・Rust のプロセス・保存先の停止で記帳を止めない |
| 実行時例外 | 実装の誤り、内部で不変条件が破れた | `Control.Exception`（`SomeException`） | どこでも | 最上位でだけ捕捉し、安全に異常終了する |

```haskell
data InfrastructureError
  = StoreError StoreError           -- Locked, Stale, Diverged, ReadFailed, WriteFailed, StorageFull, UnsupportedFormat
  | CryptoError CryptoError         -- KeyStoreUnavailable, KeyNotFound, DecryptFailed, SignatureInvalid, UnknownAlgorithm
  | StorageProviderError StorageId StorageError   -- 9.12.1
  | IpcError IpcError               -- EngineNotRunning, ConnectionRejected, ProtocolVersion, MessageTooLarge
  | NetworkError NetworkError       -- PeerUnreachable, AuthenticationFailed, TransferAborted
  | PasskeyError PasskeyError       -- 本人確認の失敗（hasskey の HasskeyError：QR・近接性・中継・認証器・検証）（6.25.10）
```

規則：

1. **ドメイン層は `throw` / `error` / `undefined` / 部分関数を使わない。** 業務上の失敗は必ず `Left` で返す。
2. **一度に全部を示す検証には `Validation` を使う**（UX-012, FR-CLS-002）。
3. **Infrastructure は IO 例外を外に漏らさない。** 同期例外だけを捕まえて `InfrastructureError` に変換し、操作対象（パス・保存先の ID・端末の ID）を構成子に持たせる。秘密・平文の会計データを持たせない。
4. **Application は `ExceptT AppError IO` で書く。** 書込は `bracket` でロックの解放を保証する。
5. **実行時例外は最上位（`Interface`）でだけ捕まえる。** 終了コード 70 で「内部エラー（不具合）」とし、例外の要約と再現情報（コマンド、OWL の版）を表示する。会計データの内容・秘密は表示しない（NFR-SEC-007, NFR-SEC-013）。
6. **非同期例外は握り潰さない。** `bracket` によるロック解放と一時ファイルの破棄だけを行い、再送出する。
7. **セキュリティ上の失敗を弱い方式で回避しない。** 復号・署名の検証・鍵の保管に失敗したら、平文の保存や検証の省略に切り替えず、失敗として示す（NFR-SEC-016）。
8. **表示は Interface 層だけが行う**（11.5）。

| 分類 | 終了コード（11.6） |
| --- | --- |
| `DomainError` | 1 |
| `InfrastructureError` | 4 |
| 実行時例外 | 70 |
