# OWL 基本設計書

| 項目 | 内容 |
| --- | --- |
| 製品名称 | OWL |
| 文書名称 | OWL 基本設計書 |
| バージョン | 0.1（初版ドラフト） |
| 作成日 | 2026年12月2日 |
| 入力文書 | OWL 要件定義書 v1.1（docs/requirements.md） |
| 開発言語 | Haskell（GHC 9.14 系 / base 4.22、GHC2024） |
| 設計方法 | Domain-Driven Design / Clean Architecture / Event Sourcing / Test-Driven Development |

---

# 1. はじめに

## 1.1. 目的と範囲

本書は、要件定義書 v1.1 の要件を満たすためのシステム構成、ドメインモデル、永続化方式、CLI 体系、非機能設計およびテスト設計を定める。

本書が定めるもの：

- Bounded Context、集約、エンティティ、値オブジェクト、ドメインサービスの構成と責務
- 各集約が保証する不変条件と、それを検証するテストの観点
- 永続化形式、トランザクション境界、履歴と過去状態の再現方式
- CLI のコマンド体系、出力、エラー表示、終了コード
- 要件定義書 第29章の採用仕様（DEC-001〜023）と制約の具体化

本書が定めないもの（詳細設計書・データ形式仕様書で定める）：

- 個々の関数の完全なシグネチャと実装
- イベントペイロードの全項目、JSON スキーマの全定義
- メッセージ文言の確定版

本書中の Haskell コードは型の骨格を示すスケッチであり、名前・フィールドは詳細設計で変更し得る。ただし、型が表現している不変条件と責務の分担は本書の決定事項とする。


## 1.2. 設計の基本方針

| ID | 方針 | 根拠となる要件 |
| --- | --- | --- |
| D1 | ドメイン層を純粋関数のみで構成し、システムで最も厚い層とする。IO、時計、乱数、ファイルはドメイン層に入れない。 | NFR-MNT-002, NFR-MNT-005, 3.7 |
| D2 | 帳簿の正本を「追記のみのドメインイベント列」とする（Event Sourcing）。現在状態・過去状態はイベントの再生で得る。 | 3.5, FR-HIS-*, FR-VER-*, DR-030 |
| D3 | 残高・未消込残高・状態・会計グラフは保存せず、イベントから導出する。 | DR-032, FR-LDG-005, NFR-ACC-005 |
| D4 | 帳簿は一つのディレクトリであり、外部サーバー・外部アカウントを持たない。形式は公開されたテキスト（JSON）とする。 | 3.9, NFR-LOC-*, DR-040, DR-041 |
| D5 | すべての不変条件は、テスト（例示テストまたは性質テスト）として先に書く。 | 23章, NFR-MNT-005 |
| D6 | 要件 ID に紐付かない集約、型、抽象化、外部基盤を追加しない。将来機能は「拡張点」を記述するに留め、実装しない。 | 3.11, 28章末尾 |
| D7 | 不明・未検証・未対応を「正常」と同じ表現にしない。すべての検証結果は 6 値（Passed/Info/Warning/Error/NotChecked/NotApplicable）で表す。 | 3.10, 21.3, AC-048, DEC-014 |
| D8 | 保存の履歴・複製・統合は Git に委ね、OWL は会計イベントの追記と意味的検証に専念する。Git の機能を再実装しない。 | 29.1, DEC-007, DEC-008 |
| D9 | 業務上の失敗（DomainError）、環境の失敗（InfrastructureError）、プログラムの異常（実行時例外）を別の型・別の経路で扱う。 | 3.10, NFR-REL-005, 3.5 |
| D10 | 書き込み（不変条件の維持）と読み取り（根拠付きの回答）を分ける（CQRS）。説明可能性は読み取りモデルで実現する。 | 3.1, FR-TRC-*, 4.4 |


## 1.3. 記法

- 要件 ID（FR-*, NFR-*, DR-*, UX-*, INV-*, AC-*, UC-*）は要件定義書の ID を指す。
- 本書で新たに定義する ID：設計方針 `D*`、集約不変条件 `<集約略号><番号>`（例：`J1`）、検証項目 `CHK-*`、性質テスト `P-*`、エラーコード `E-*`。
- 「確定」は Posted / Confirmed / Closed / Finalized の総称とし、「下書き」は Draft / Proposed の総称とする。
- 優先度 P0〜P3 は要件定義書 24章の定義に従う。本書で P1 以降と記した設計は拡張点の記述であり、初期リリースでは実装しない。


# 2. 採用仕様の具体化

要件定義書 第29章の採用仕様（DEC-001〜DEC-023）と制約（29.1〜29.3）を、本書でどのように具体化したかを示す。

本章の「DEC-nnn」は要件定義書の採用仕様 ID である。会計判断の識別子（`DEC-` に 16 進 8 桁が続く表示形式、5.2）とは別物である。

## 2.1. 採用仕様

| 採用仕様 | 要件定義書の内容 | 本書での具体化 | 該当節 |
| --- | --- | --- | --- |
| DEC-001 | Apache License 2.0 | 依存ライブラリは Apache-2.0 と両立するライセンス（BSD・MIT・Apache 等）に限る。 | 3.4 |
| DEC-002 | Linux、macOS、Windows | Windows 10/11（x86_64）、Linux（x86_64, glibc）、macOS（arm64）。CI で三環境のテストを実行する。 | 12.6 |
| DEC-003 | Git 風のコマンド体系、対話・非対話 | `owl <コマンド> [下位コマンド]` の体系。必須項目が不足し端末が対話可能なら質問で補い、非対話時は不足項目を列挙してエラーとする。 | 11 |
| DEC-004 | JSON を正本、TOML を設定形式 | 会計上の意味を持つ情報（ドメインイベント列）は JSON とする。会計上の意味を持たない設定（帳簿の識別、利用者名、表示言語、取込プロファイル定義）は TOML とする。取込に使用したプロファイルは内容の写しを取込イベントに含め、TOML の後日の変更が過去の取込の再現を妨げないようにする。 | 9.1, 9.2, 6.4.3 |
| DEC-005 | SHA-256 によるコンテンツアドレス | `evidence/sha256/<先頭2文字>/<ハッシュ>` に保存する。 | 9.5 |
| DEC-006 | UUIDv7。証憑内容は SHA-256 | 全エンティティの識別子を UUIDv7 とし、画面には種別接頭辞と UUID 末尾 8 桁を表示する。UUIDv7 の時刻部は順序の根拠にしない。 | 5.2 |
| DEC-007 | Git による帳簿の履歴管理 | 帳簿ディレクトリを Git リポジトリとする。保存（コミット）、タグ、過去状態の取得、未保存の確認、バックアップは Git を呼び出して行う。OWL は会計イベントの追記と意味的検証だけを担う。 | 9.7, 6.14 |
| DEC-008 | Git による統合と会計上の意味的検証 | 統合は Git で行い、統合後のイベント列を OWL が第7章の検証で意味的に検証する。検証できる範囲の競合検出は初期リリースで提供する。統合の確定・中止を行う `owl merge` は要件定義書 24.4 に従い P1 とする。 | 9.8 |
| DEC-009 | TOML による列マッピング。UTF-8、CP932 | `profiles/<name>.toml` で定義する。 | 6.4.3 |
| DEC-010 | IFRS の会計要素を参照した階層型科目体系 | 勘定科目を「要素（資産・負債・資本・収益・費用）→ 表示区分（集計科目）→ 転記科目」の木構造とする。財務諸表の表示行は木から決まる。 | 6.1.2, 6.12.2, 付録A |
| DEC-011 | 発生主義と、対応範囲における取得原価 | 既定方針の測定基礎を取得原価とする。対応外の測定基礎（公正価値等）による判断は手動判断とする。 | 6.6, 付録B |
| DEC-012 | Full IFRS を参照。完全準拠は主張しない | 方針の参照基準は Full IFRS とする。システムが対応する処理区分ごとに参照した基準を方針に記録し、それ以外は未対応として表示する。準拠の主張は常に行わない。 | 6.6, 付録B |
| DEC-013 | 固定資産の基本管理、定額法、処分、見積り履歴を MVP に含める | 経済的資源、資産評価、定額法の償却予定と確定償却、処分、見積り変更の履歴を初期リリースに含める（REQ-CHG-001 により P0）。償却仕訳は自動で生成し、確定は利用者の確認を経る。 | 6.15 |
| DEC-014 | Error、Warning、Info、Not Checked、Not Applicable、Passed を区別 | 検証結果を 6 値の `CheckStatus` とする。Error は締めを阻害する。Warning と Not Checked は理由付きの承認がなければ締められない。 | 5.6, 7 |
| DEC-015 | 証憑の有無と不足・不要の理由を管理 | 証憑の充足状態を「証憑あり・不要宣言・取得不能宣言・未登録」で区別する。 | 6.3.3 |
| DEC-016 | 判断の記録・方針管理・組込みの決定論的計算をP0、利用者定義の判断規則・自動提案・定型取引の自動判断をP1、汎用ルールエンジン・生成AIをP3（REQ-CHG-002） | P0：判断の手動記録・確定（6.7）、組込み計算（定額法、6.15.2）と計算条件の追跡（`Calculation`、主体 `System`）。P1：会計方針の版に含める利用者定義の判断規則と、規則による提案・規則ごとに明示的に有効化した自動確定（6.7.5）。同一性判定と消込は提案のみ。汎用ルールエンジンは作らない。 | 6.7, 6.7.5, 6.15 |
| DEC-017 | 税務を財務会計から分離し、税務計算は将来対応 | 境界のみを定義する。 | 6.16 |
| DEC-018 | CSV、JSON を初期対応。hledger を優先的な拡張対象 | 初期は CSV / JSON。P1 で hledger、その後 Beancount。 | 10.4 |
| DEC-019 | 10 万仕訳、10 年間の会計情報を想定した性能評価 | 再構築可能な状態キャッシュを導入し、二つの規模で目標値を定める。 | 9.10, 12.4 |
| DEC-020 | 英語、日本語 | 表示文言を英日の二言語で持ち、設定または環境変数で切り替える。表示言語は計算結果に影響しない。 | 11.1, 12.6 |
| DEC-021 | 入力、結果、根拠、方針、主体、時点、由来を保持 | 会計判断の `inputs`、`outcome`、`basis`、`policy`、`actor`、`decidedOn` / `effectiveOn`、`subjects` / `basedOn` / `rule` に対応させる。 | 6.7.1 |
| DEC-022 | 確定記録は原則不変。例外的な削除手順を定義 | 例外的な削除は `owl redact` だけで行う。対象は証憑ファイルと自由記述の文字列に限り、金額・日付・科目・識別子・関係は削除できない。Git 履歴からの完全な除去は Git の機能で利用者が行い、手順を文書化する。 | 9.11 |
| DEC-023 | 期間の再開は明示的な操作、理由の記録、旧確定状態の保持 | 理由を必須とし、締め記録と締めタグを保持する。再開は最後に締めた期間から逆順に行う。 | 6.11.3 |

## 2.2. 技術選定・会計・初期リリースの制約

| 制約（要件定義書 29.1〜29.3） | 本書での対応 |
| --- | --- |
| Haskell、DDD / Clean Architecture、単一 CLI | 3 章、4 章 |
| 会計上の情報と関係を型で表現する | 5 章、6 章の型、6.13.1 |
| 主要な計算・検証を純粋な処理とする | 1.2 D1、4.3 |
| 中央サーバーを必須としない | 9.7、9.8（リモートは利用者が任意に選ぶ Git リモート） |
| Git の履歴管理機能を再実装しない | Tx の連鎖ハッシュ、独自の参照・タグ・バックアップ形式を持たない。履歴・タグ・過去状態・複製・バックアップは Git から得る（9.7） |
| グラフデータベースを必須としない | 会計グラフは導出する（6.13） |
| 検索用インデックスは必要に応じて導入する | 初期は導入せず、状態キャッシュ上で検索する（9.10） |
| 再構築可能なキャッシュを正本としない | 9.10 |
| 生成 AI を必須構成としない | 依存しない |
| 財務会計と税務会計、事実と判断、判断と確定仕訳、決済と消込、消込と照合、資源と資産評価を区別する | 6.16、6.5〜6.10、6.15 |
| 会計上の確定と Git のコミットを区別する | 9.7 |
| 会計グラフと Git の履歴グラフを区別する | 6.13.3、6.14.2 |
| 機能通貨は日本円、単一帳簿・単一元帳 | 5.1、6.12.1 |
| 単一端末による更新を基本とする | 8 章（帳簿単位のロック）、9.8 |
| 高度な分散マージは段階的に実装する | 9.8 |
| 法定税務申告・IFRS 完全準拠を主張しない | 6.6 PO5、6.16 |


# 3. アーキテクチャ

## 3.1. レイヤ構成

```
┌──────────────────────────────────────────────────────────┐
│ Interface (CLI)        引数解析・表示・終了コード             │
│   Owl.Cli.*            optparse-applicative                │
└───────────────┬──────────────────────────────────────────┘
                │
┌───────────────▼──────────────────────────────────────────┐
│ Application            読込 → decide → 追記 / 照会 / 影響確認 │
│   Owl.Application.*                                        │
└───────┬──────────────────────────────┬───────────────────┘
        │                              │
┌───────▼──────────────────────┐ ┌─────▼────────────────────┐
│ Domain（純粋）                 │ │ Infrastructure (IO)       │
│   Owl.Domain.*                │◄┤   Owl.Infrastructure.*   │
│   decide / apply / 検証 / 照会 │ │   Tx ストア・証憑・CSV・  │
│   依存: base, containers,      │ │   ロック・乱数・時計        │
│         text, time のみ        │ └──────────────────────────┘
└──────────────────────────────┘
```

依存規則：

- Command と Query の入口（ハンドラ）はどちらも Domain の外にある。Command の入口は `Application/Command`、Query の入口と読み取りモデルは `Query`（アプリケーション層と同じ高さ）。Command 側の業務判断はドメイン層だけが担う。
- Domain は他のどの層も import しない。IO 型を含む関数を持たない。
- Infrastructure は Domain の型（イベント、識別子）を符号化・復号するために Domain を参照する。
- Application は Domain と Infrastructure を組み合わせる薄い層とする。
- Interface は Application を呼び、Domain の結果型を表示に変換する。

ポート（インターフェース型）について：永続化の実装は一つ（ファイルシステム）しか存在しないため、Application と Infrastructure の間に抽象ポートを置かない（D6）。ドメインロジックは純粋関数としてテストされるため、テストのための差し替え口も不要である。二つ目の実装（例：インメモリストア、別形式）が必要になった時点で、関数のレコードとしてポートを導入する。


## 3.2. 処理の流れ

更新コマンド：

```
owl <cmd>
  → 引数解析（Interface）
  → 帳簿ロック取得（Infrastructure）
  → Tx ファイル列の読込・検証・復号（Infrastructure）
  → replay : [Tx] → BookState（Domain）
  → decide : Context → Command → BookState → Either DomainError Accepted（Domain）
  → --dry-run なら：影響確認を表示して終了（Application）
  → Tx ファイルの原子的追記（Infrastructure）
  → ロック解放 → 結果表示（Interface）
```

照会コマンド：

```
owl <query>
  → 読込・検証・復号
  → replay（--at 指定時は指定 Tx までの前方部分のみ）
  → 照会関数（Domain、純粋）
  → 表示
```

照会コマンドはロックを取得しない。書込は「一時ファイル → 名前変更」で行うため、読込側が書込途中の Tx を読むことはない（9.3）。


## 3.3. モジュール構成

単一の cabal パッケージに、ライブラリ・実行ファイル・テストスイートを置く（27.4：単一 CLI アプリケーション）。

```
owl.cabal
app/Main.hs                     -- main = runOwl =<< getArgs  のみ
src/Owl/
  Domain/
    Shared/   Money Id Time Actor Reason Ref Check Validation
    Book/     Book Account Chart
    Period/   FiscalYear Close
    Evidence/ Evidence
    Ingestion/ Profile Observation Matching
    Fact/     BusinessEvent
    Policy/   Policy
    Decision/ Decision Treatment
    Ledger/   Journal Posting Balance Reversal
    Clearing/ OpenItem Clearing
    Reconciliation/ Reconciliation
    Reporting/ Statement Finalized
    Asset/    Resource Valuation Depreciation
    Trace/    Link Graph Provenance Explain
    History/  Diff Log
    Integrity/ Checks Readiness
    Event.hs      -- DomainEvent（永続化されるイベントの和型）
    State.hs      -- BookState, apply, replay
    Command.hs    -- Command（和型）, decide（各コンテキストへ委譲）
  Query/          -- 読み取り側（4.4）の入口と読み取りモデル。アプリケーション層と同じ高さ
    OpenItemView.hs BalanceExplanation.hs StatementView.hs TraceGraph.hs ...
  Application/    -- 書き込み側の入口。業務判断は持たない
    Command/      -- ハンドラ：状態の読込 → ドメインの判断 → 一連のイベントの原子的な保存
    Port/         -- リクエスト DTO・レスポンス DTO と、ドメインの型との詰め替え
    Run.hs        -- 更新コマンドの実行（読込→decide→追記）。ExceptT AppError IO
    Query.hs      -- 照会の実行（--at の解決を含む）
    Impact.hs     -- 影響確認（10.2）
    Export.hs     -- エクスポート
  Infrastructure/
    Store.hs      -- Tx ファイル、ロック、原子的書込
    Codec.hs      -- JSON 符号化・復号・アップキャスト
    EvidenceStore.hs
    Csv.hs        -- バイト列 → セル列（文字コード変換を含む）
    Git.hs        -- git コマンドの呼出し（commit, tag, ls-tree, cat-file, bundle, status）
    Config.hs     -- TOML（owl.toml, .owl/config.toml, profiles/*.toml）
    Cache.hs      -- 状態キャッシュ（9.10）
    Entropy.hs    -- UUIDv7 生成（時計＋OS 乱数）
    Errors.hs     -- IO 例外 → InfrastructureError の変換
  Cli/
    Parser.hs
    Render/*.hs   -- 表示（文言はここに集約）
    Run.hs        -- runOwl :: [String] -> IO ExitCode。実行時例外の最上位捕捉（3.5）
    Messages/     -- 表示文言（en, ja）
test/
  Domain/...      -- コンテキストごとのテスト
  Property/...    -- 性質テスト
  Store/...       -- 永続化・障害テスト
  Acceptance/...  -- CLI を通した受入テスト（ゴールデン）
  Support/...     -- Given-When-Then ハーネス、テストデータビルダー
```

命名上の注意：「経済的事実（経済イベント, Business Event）」と、永続化単位である「ドメインイベント（DomainEvent）」を混同しないため、経済的事実のコンテキストを `Fact`、型を `BusinessEvent` と呼ぶ。


## 3.4. 依存ライブラリ

NFR-MNT-006 に従い、以下に限定する。ネットワーク通信を行うライブラリは含めない（NFR-SEC-001）。

| ライブラリ | 用途 | 使用層 |
| --- | --- | --- |
| base, containers, text, time | 基本型、Map/Set、文字列、日付 | 全層 |
| bytestring | ファイル入出力 | Infrastructure |
| aeson | Tx ファイルの JSON 符号化 | Infrastructure |
| cassava | CSV の字句解析（引用符・改行を含むフィールド） | Infrastructure |
| cryptohash-sha256 | 証憑・取込ファイル・プロファイルのハッシュ | Infrastructure |
| entropy | UUIDv7 の乱数部 | Infrastructure |
| uuid-types | UUID の表現と解析 | 全層 |
| toml-parser | TOML 設定の読込（DEC-004） | Infrastructure |
| binary | 状態キャッシュの直列化（9.10） | Infrastructure |
| process | git コマンドの呼出し（DEC-007） | Infrastructure |
| mtl | `ExceptT` / `MonadError`（3.5） | Application, Infrastructure |
| safe-exceptions | 同期・非同期例外の区別、`bracket`、`catchAny`（3.5） | Infrastructure, Interface |
| directory, filepath | ファイル操作 | Infrastructure |
| optparse-applicative | CLI 引数解析 | Interface |
| hspec, QuickCheck | テスト | test のみ |
| temporary | テスト用一時ディレクトリ | test のみ |

外部コマンド：Git 2.30 以上（DEC-007, 9.7）。

採用しないもの：`annotated-exception`（`InfrastructureError` の構成子にパスやコマンドを持たせれば足りる）、`validation`（10 行程度の Applicative を共有カーネルに置く）。必要が明らかになった時点で再検討する。

現行 owl.cabal からの変更：

- `brick`, `vty` を削除する（TUI は要件にない。CLI のみ）。
- `mtl`、`safe-exceptions` は残す（3.5 のエラー処理で使う）。
- `library` と `test-suite` を追加し、すべてのコンポーネントで `default-language: GHC2024` を共通設定（`common`）に置く。


## 3.5. エラー処理

業務上の失敗とプログラム自体の異常を同じ型に入れない。失敗を三つに分類し、層ごとに表現を固定する。

| 分類 | 例 | 表現 | 発生する層 | 処理方針 |
| --- | --- | --- | --- | --- |
| `DomainError` | 貸借不一致、締め済み期間への転記、過剰消込、二重償却 | ADT ＋ `Either` | Domain | 利用者に原因と修正方法を示す（5.7） |
| `InfrastructureError` | ロック取得失敗、ファイル読書き失敗、容量不足、形式未対応、Git の失敗 | ADT（Infrastructure で例外から変換） | Infrastructure | 帳簿を変更せず中断し、復旧操作を示す |
| 実行時例外 | 実装の誤り、内部で不変条件が破れた、予期しない例外 | `Control.Exception`（`SomeException`） | どこでも | 最上位で捕捉し、安全に異常終了する |

```haskell
-- Domain：純粋。例外を投げない
decide   :: Context -> Command -> BookState -> Either DomainError Accepted
validate :: BookState -> JournalEntry -> Validation (NonEmpty Violation) PostedEntry

-- Infrastructure：IO 例外は境界で捕まえて型付きの失敗に変換する
data InfrastructureError
  = Locked LockHolder | ReadFailed FilePath IOErrorType | WriteFailed FilePath IOErrorType
  | UnsupportedFormat FilePath Version | Corrupted FilePath Text
  | GitNotFound | GitFailed [String] ExitCode Text

-- Application：想定内の失敗を統合する
data AppError = Domain DomainError | Infrastructure InfrastructureError
runCommand :: Command -> ExceptT AppError IO Accepted
```

規則：

1. **ドメイン層は `throw` / `throwIO` / `error` / `undefined` / 部分関数（`head`, `fromJust` 等）を使わない。** 12.5 の静的確認で禁止する。業務上の失敗は必ず `Left` で返す。
2. **一度に全部を示す検証には `Validation` を使う。** `Either` は最初の失敗で止まるため、仕訳の検証や締め準備のように複数の不備を同時に示すべき処理では、すべての違反を集めて返す（UX-012, FR-CLS-002）。`Validation` は共有カーネルに置く 10 行程度の Applicative とし、外部パッケージを追加しない。
3. **Infrastructure は IO 例外を外に漏らさない。** ファイル・プロセス操作は `safe-exceptions` の `tryIO` / `try` で同期例外だけを捕まえ、`InfrastructureError` に変換する。変換時に操作対象のパスや Git コマンドを構成子に持たせ、文脈を失わない。
4. **Application は `ExceptT AppError IO` で書く。** `do` 記法で失敗を伝播させ、書込を伴う処理は `bracket` でロックの解放を保証する。
5. **実行時例外は最上位（`Owl.Cli.Run.runOwl`）でだけ捕まえる。** `safe-exceptions` の `catchAny` で同期例外を捕まえ、終了コード 70 で「内部エラー（不具合）」として、例外の要約と再現情報（コマンド、OWL の版、最終 Tx）を表示する。会計データの内容は表示しない（NFR-SEC-007）。
6. **非同期例外（Ctrl-C 等）は握り潰さない。** `bracket` によるロック解放と一時ファイルの破棄だけを行い、再送出する。書込は「一時ファイル → 名前変更」で行うため（9.3）、どの時点で中断しても帳簿は直前の Tx までの状態に留まる。
7. **表示は Interface 層だけが行う。** `DomainError` は修正方法、`InfrastructureError` は復旧操作、実行時例外は不具合の報告方法を案内する（11.5）。

| 分類 | 終了コード（11.6） |
| --- | --- |
| `DomainError` | 1 |
| `InfrastructureError` | 4 |
| 実行時例外 | 70 |


# 4. 境界づけられたコンテキスト

## 4.1. コンテキスト一覧

要件定義書 27.3 の責務候補を、以下のコンテキストとして確定する。

| コンテキスト | 責務 | 集約 | 主な要件 | 初期 |
| --- | --- | --- | --- | --- |
| Shared Kernel | 金額、識別子、日付、主体、参照、検証結果 | （値オブジェクトのみ） | DR-*, FR-TRC-001 | P0 |
| Book | 帳簿、勘定科目 | Book, Account | FR-BOOK-*, FR-ACC-* | P0 |
| Period | 会計年度、会計期間 | FiscalYear | FR-PRD-* | P0 |
| Evidence | 証憑、証憑の関連付け、証憑不要宣言 | Evidence, EvidenceLink, EvidenceWaiver | FR-EVD-* | P0 |
| Ingestion & Matching | 取込プロファイル、取込、観測情報、同一性判定 | ImportProfile, ImportBatch, Observation | FR-IMP-*, FR-MAT-* | P0 |
| Fact | 経済的事実と事実間の関係 | BusinessEvent, FactLink | FR-EVT-* | P0 |
| Policy | 会計方針とその版、判断規則 | AccountingPolicy | FR-POL-* | P0（判断規則は P1） |
| Decision | 会計判断 | AccountingDecision | FR-DEC-* | P0 |
| Ledger | 仕訳、転記、取消・訂正、元帳照会 | JournalEntry | FR-JNL-*, FR-LDG-*, FR-COR-* | P0 |
| Clearing | 債権債務（未消込明細）、消込 | Clearing（OpenItem は導出） | FR-OPN-*, FR-CLR-* | P0 |
| Reconciliation | 外部明細との照合 | Reconciliation | FR-REC-* | P0 |
| Closing | 締め、再開、締め準備評価 | PeriodClose | FR-CLS-* | P0 |
| Reporting | 財務諸表の計算、確定報告 | FinalizedReport | FR-RPT-* | P0 |
| Traceability | 会計グラフ、由来、説明 | （導出のみ） | FR-TRC-*, FR-GRP-* | P0 |
| History | Git 参照の解決、意味的差分、時点照会、変更履歴 | （導出のみ。保存の履歴は Git） | FR-DIF-*, FR-HIS-*, FR-VER-* | P0 |
| Asset Subledger | 経済的資源、会計上の評価、定額法償却、処分 | EconomicResource, AssetValuation | FR-AST-* | P0（FR-AST-004 は P2） |
| Tax | 税務上の判断と計算 | （未定義） | FR-TAX-* | P2 |

Tax を除き、すべてのコンテキストは単一プロセス内のモジュール名前空間として実装する（27.4：論理分離と物理分離の区別）。


## 4.2. コンテキストマップ

```
           Evidence ◄─────────────── 証憑の関連付け（全コンテキストから）
              ▲
              │ ObservedFrom（取込元 CSV）
 Ingestion & Matching ──Identifies──► Fact ◄──FactLink（Settles 等）
                                       ▲
                    Policy ──適用版──► Decision ──Recognizes/Measures──┘
                                       │
                                       ▼ DerivedFrom
 Period ──転記可否──────────────────► Ledger ◄──── Opening（期首残高）
   ▲                                   │ 確定仕訳明細
   │                     ┌─────────────┼──────────────┐
   │                     ▼             ▼              ▼
   │                 Clearing   Reconciliation    Reporting
   │                     │             │              │
   └───── Closing ◄──────┴─────────────┴──────────────┘
              （全コンテキストを読み、締め記録を書く）

 Traceability / History：全コンテキストの状態とイベント列を読み取るのみ
 Tax（P2）：Fact・Decision・Ledger を読み取るのみ。Ledger へは書き込まない
```

上流・下流の規則：

- 矢印の向きに参照が流れる。下流コンテキストの集約は上流の識別子を保持してよいが、上流は下流を参照しない（例：仕訳は会計判断を参照する。会計判断は仕訳を参照しない）。
- 逆方向の追跡（FR-TRC-004）は保存された逆参照ではなく、Traceability の導出グラフで実現する。


## 4.3. 中核パターン（decide / apply）

すべてのコンテキストは同じ形を取る。

```haskell
-- 実行文脈：時計・主体・識別子供給を外から渡すことで decide を純粋に保つ
data Context = Context
  { ctxNow   :: UTCTime        -- 記録日時（Tx ヘッダに入る）
  , ctxActor :: Actor
  , ctxIds   :: IdSupply       -- 無限の乱数接尾辞列。テストでは固定列を渡す
  }

data Accepted = Accepted
  { events  :: [DomainEvent]   -- 空でない
  , notices :: [Notice]        -- 受理したが利用者に伝えるべき事項（例：取引先不一致）
  }

decide :: Context -> Command -> BookState -> Either DomainError Accepted
apply  :: TxHeader -> BookState -> DomainEvent -> BookState    -- 全域関数。検証しない
replay :: [Tx] -> BookState                                   -- foldl' による再生
```

規則：

1. **検証は decide でのみ行う。** apply は「既に起きた事実」を状態に反映するだけであり、失敗しない。
2. **一つのコマンドは一つの Tx になる。** decide が返したイベント列は一つの Tx ファイルとして原子的に保存される（8章）。
3. **decide は他コンテキストの状態を読み取り専用で参照できる。** ただし 4.2 の上流方向に限る。
4. **apply は Tx ヘッダ（Tx ID・連番・記録日時・主体）を各エンティティの生成・変更記録に刻む。** これが時間的追跡（FR-TRC-010）と記録上の時点（FR-HIS-011）の根拠になる。
5. **読込時の外部改変は decide を経ていない。** そのため読込後に第7章の帳簿全体検証で不変条件を再確認する（FR-VER-006）。

```haskell
data BookState = BookState
  { book :: Book.State, accounts :: Account.State, periods :: Period.State
  , evidence :: Evidence.State, ingestion :: Ingestion.State, facts :: Fact.State
  , policies :: Policy.State, decisions :: Decision.State, ledger :: Ledger.State
  , clearings :: Clearing.State, reconciliations :: Reconciliation.State
  , closes :: Close.State, reports :: Report.State, assets :: Asset.State
  , txLog :: Seq TxHeader }
```


## 4.4. CQRS：説明可能性のための読み取りモデル

イベントソーシング（4.3）は、確定した記録を失わないための**記録の手段**である。記録が残っているだけでは、利用者は「この数字はどこから来たのか」に答えられない。OWL の説明可能性（3.1 Traceability First、FR-TRC-*）は、書き込みと読み取りを分け、**読み取り側を利用者の問いに答える形で設計する**ことで実現する。

```
             Command                                   Query
 ┌───────────────────────────────┐        ┌──────────────────────────────────────┐
 │ 集約・decide・ドメインサービス │        │ 読み取りモデル（射影）                 │
 │ 不変条件を守る                 │ events │ 利用者の問いに、根拠付きで答える       │
 │ Either [Error] [Event]        ├───────►│ View / Explanation                    │
 │ 検証に必要な最小限の状態だけ   │        │ 会計日軸・記録軸の時点指定             │
 └───────────────────────────────┘        └──────────────────────────────────────┘
        Owl.Domain.<コンテキスト>                     Owl.Query.<読み取りモデル>
```

| 観点 | 書き込み側（Command） | 読み取り側（Query） |
| --- | --- | --- |
| 責務 | 不変条件の維持、イベントの決定 | 問いへの回答と、その根拠の提示 |
| 入力 | コマンドと、検証に必要な最小限の状態 | イベント列（全体または時点までの前方部分） |
| 出力 | `Either [Error] [Event]` | 答え ＋ 根拠（構成要素、由来、規則、計算、訂正の経緯、記録 Tx） |
| 依存 | 読み取りモデルに依存しない | 書き込み側のイベントにだけ依存する |
| 形 | 集約ごと | 問いごと（同じイベントから複数のモデルを作ってよい） |

規則：

1. **集約に問い合わせ用の機能を持たせない。** 一覧・集計・説明は読み取りモデルの責務である。集約が持つのは、自分の不変条件と状態遷移に必要な振る舞いだけ（4.1 のモデル貧血の防止と矛盾しない）。
2. **書き込み側の検証に読み取りモデルを使わない。** 過剰消込の防止に必要な「明細の当初金額と有効な充当額の合計」のように、検証に必要な値は書き込み側が自分の状態から求める。読み取りモデルの都合で不変条件が変わらないようにする。
3. **読み取りモデルの答えには必ず根拠を付ける。** 金額なら寄与した明細と寄与額、状態なら判定に使った記録、関係なら関係の種類・金額・適用日・記録 Tx・取消や訂正の理由。根拠を辿れない部分は「不足」として明示する（FR-TRC-025）。
4. **時点を指定できるようにする。** 会計日軸（`--as-of`）と記録軸（`--at`）の両方で問えるようにし、後から記録された関係を過去にもあったかのように見せない（FR-GRP-010, FR-HIS-012）。
5. **読み取りモデルは使い捨ててよい。** 正本はイベント列であり、読み取りモデルはいつでも再構築できる（9.10 の状態キャッシュと同じ扱い）。

主な読み取りモデル：

| 読み取りモデル | 答える問い | 根拠として返すもの | 要件 |
| --- | --- | --- | --- |
| `OpenItemView` | この債権債務はいくら残っているか。何によって決済されたか | 当初金額、有効な充当（消込・金額・適用日・解消側明細）、取消・訂正された充当とその理由、発生原因（仕訳→判断→事実→証憑） | FR-OPN-*, FR-CLR-011, UC-004〜007 |
| `BalanceExplanation` | なぜこの残高か | 寄与明細と寄与額、由来ごとのまとまり、計算式 | FR-LDG-003, FR-TRC-021, 17.5 |
| `StatementView` | 財務諸表の各行はどう集計されたか | 表示行ごとの寄与明細、集計条件、適用方針 | FR-RPT-*, FR-TRC-020〜022 |
| `TraceGraph` | この情報は何から生まれ、何に影響したか | 意味のある関係（6.13.1）と経路、既出ノード・省略の明示 | FR-TRC-*, FR-GRP-* |
| `DecisionExplanation` | なぜこの会計処理をしたか | FR-TRC-013 の 7 つの問いへの回答 | FR-DEC-*, FR-TRC-013 |
| `ChangeLog` / `SemanticDiff` | 何が・いつ・誰によって・なぜ変わったか | Tx、主体、理由、財務への影響 | FR-HIS-*, FR-DIF-* |
| `StatusView` | 何が未処理で、締めるには何が必要か | 検証項目ごとの結果と対象（第 7 章） | UX-004, FR-CLS-* |

命名：読み取りモデルは `*View`、説明を返すものは `*Explanation` とする（CLAUDE.md の命名規則に追加）。


# 5. 共有カーネル

## 5.1. 金額

```haskell
data Currency = JPY                          -- 初期対応は日本円のみ（4.2）
  deriving (Eq, Ord, Show, Bounded, Enum)

data Money = Money { currency :: Currency, minor :: Integer }   -- 最小通貨単位の整数
newtype Positive = Positive Money             -- 0 より大きい金額。仕訳明細・消込金額に使う

mkPositive :: Money -> Maybe Positive
plus       :: Money -> Money -> Either CurrencyMismatch Money
minorUnits :: Currency -> Int                -- JPY = 0

data RoundingMode = Down | Up | HalfUp | HalfEven
data RoundingTrace = RoundingTrace { exact :: Rational, rounded :: Integer, mode :: RoundingMode }
roundMoney :: RoundingMode -> Currency -> Rational -> (Money, RoundingTrace)
```

| 決定 | 内容 | 要件 |
| --- | --- | --- |
| 精度 | 金額は最小通貨単位の `Integer` で保持する。浮動小数点数をドメイン層で使用しない（12.5 の静的確認で禁止）。 | DR-001 |
| 通貨 | すべての金額は通貨を持つ。通貨の異なる加算は型付きエラーで拒否する。 | DR-002, INV-017 |
| 未対応通貨 | 入力境界（CLI・CSV 正規化）で ISO 4217 コードを解釈し、`JPY` 以外は `E-SHR-001 UnsupportedCurrency` とする。読み飛ばさない。 | DR-003 |
| 端数処理 | 中間計算は `Rational` で行い、確定時に一度だけ丸める。丸めの方式・丸め前の値・差額を `RoundingTrace` として計算結果に残す。 | DR-004, FR-TRC-014 |
| 符号 | 仕訳明細は「借方/貸方」＋「正の金額」で表し、符号付き金額を使わない。観測情報（銀行明細）は入金を正、出金を負とする符号付き金額で表す。 | FR-JNL-004 |
| 表示 | 桁区切り・通貨表記は Interface 層の責務とし、ドメインは数値のみを扱う。 | NFR-I18-003 |

多通貨（P2）の拡張点：`Currency` の構成子追加と、換算判断（Decision の一処理区分）の追加で対応する。`plus` は通貨不一致を常に拒否し続ける。


## 5.2. 識別子

```haskell
data Kind = KEvidence | KImport | KObservation | KFact | KPolicy | KDecision
          | KJournal | KClearing | KReconciliation | KClose | KReport
          | KAccount | KResource | KTx | KBook | KLink
newtype Id (k :: Kind) = Id UUID            -- UUIDv7（DEC-006）。幽霊型で種別の取り違えを型で防ぐ
data LineRef = LineRef (Id 'KJournal) Int   -- 仕訳明細：仕訳 ID ＋ 明細番号（1 始まり）
```

表示形式は「種別接頭辞 - UUID の末尾 8 桁（16 進小文字）」とする。

| 種別 | 接頭辞 | 表示例 |
| --- | --- | --- |
| 帳簿 | BOOK | BOOK-71e0b4c2 |
| 勘定科目 | AC | AC-0d4e91aa（利用者は科目コードで指定する） |
| 証憑 | EVD | EVD-5b7c20d9 |
| 取込 | IMP | IMP-c81f3a06 |
| 観測情報 | OBS | OBS-9e2a4410 |
| 経済的事実 | EVT | EVT-2f6b8d13 |
| 会計方針 | — | 利用者可読なスラッグ＋版（`owl-jp-ifrs-oriented@1`） |
| 会計判断 | DEC | DEC-a4c9e7f2 |
| 仕訳 | JE | JE-3f9a2c71 |
| 仕訳明細 | JE-…/n | JE-3f9a2c71/2 |
| 消込 | CLR | CLR-6d0e5b38 |
| 照合 | REC | REC-b25f7c94 |
| 締め | CLS | CLS-48a1d06e（Git タグ名は `close/2027-01`） |
| 確定報告 | RPT | RPT-e7c3109b |
| 関連付け | LNK | LNK-1a8f62dd |
| 経済的資源 | AST | AST-8c4b2e57 |
| トランザクション | TX | TX-f03d9a1c |

決定事項：

- **生成方式**：UUIDv7（48 ビットのミリ秒時刻＋OS 乱数）とする。生成は Infrastructure（時計と `entropy`）で行い、ドメインには `IdSupply`（無限列）として渡す。帳簿内での一意性は decide で確認する。
- **表示に末尾 8 桁を使う理由**：UUIDv7 の先頭は時刻であり、同じ時期に作った情報どうしで一致するため、短縮表示に向かない。末尾は乱数部である。帳簿内で末尾 8 桁が衝突した場合は、衝突した識別子に限り表示桁を増やす。
- **時刻部を順序の根拠にしない**：変更順序は Tx の連番と親 Tx（9.2）で決まる（DR-013）。
- **連番を使わない理由**：複製された帳簿で独立に採番すると衝突するため（DR-013, FR-DST-002）。表示順や件数から識別子を導出しない（UX-015）。
- **再利用しない**：取消・訂正・下書き破棄の後も識別子を再利用しない。
- **入力**：完全な UUID、`接頭辞-末尾8桁`、または末尾 6 桁以上で一意に定まる省略形を受け付ける。曖昧な場合は候補を列挙してエラーとする。
- **復号時の検証**：識別子は UUID 形式として検証する。ファイル名には UUID だけを使うため、これがパス走査の防止にもなる（NFR-SEC-004）。

同一性（DR-022）は識別子ではなく、性質ごとの自然キーで判定する。

| 対象 | 同一性の基準 |
| --- | --- |
| 証憑 | ファイル内容の SHA-256（DEC-006） |
| 取込 | 取込元ファイルの SHA-256 ＋ プロファイル内容のハッシュ |
| 観測情報 | 指紋（6.4.2） |
| 経済的事実 | 利用者の確認（観測情報との Identifies 関係）。自動判定しない |
| 転記 | 転記キー（6.8.3） |
| 確定報告 | 報告仕様 ＋ 基準 Tx |


## 5.3. 日付と時刻

| 型 | 内容 | 要件 |
| --- | --- | --- |
| `Day`（time パッケージ） | 会計日・発生日・決済日等の会計上の日付。タイムゾーンを持たない。 | DR-010 |
| `UTCTime` | 記録日時。Tx ヘッダにのみ置く。表示時に利用者のタイムゾーンへ変換する。 | DR-011, DR-012 |
| `PeriodId` | `2027-01` 形式の月次期間識別子 | FR-PRD-002 |
| `FiscalYearId` | 開始年による `FY2027` 形式 | FR-PRD-001 |
| `Seq` | Tx の連番。変更順序の根拠 | DR-013 |

```haskell
data FactDates = FactDates
  { occurredOn :: Day, contractedOn, invoicedOn, settledOn, availableOn :: Maybe Day }
```

変更順序は Tx の連番と親 Tx の連鎖で決まり、記録日時では決めない（DR-013）。記録日時は表示と監査のための情報である。


## 5.4. 主体と理由

```haskell
data Actor = User Text                 -- 利用者名（OWL_USER、帳簿設定、OS ユーザー名の順で決定）
           | System Process            -- 例：取込処理による重複判定
           | Rule RuleRef              -- 判断規則と方針の版（P1。DEC-016, 6.7.5）
newtype Reason = Reason Text           -- 空文字列を許さないスマートコンストラクタ
```

理由を必須とする操作：確定済み情報の訂正・取消・改訂、消込の取消、期間の再開、警告の承認、証憑不要宣言、方針の改訂、帳簿設定の変更、手動仕訳、認識しない判断、方針外の処理（手動判断）。


## 5.5. 参照と関係種別

```haskell
data EntityRef
  = REvidence (Id 'KEvidence) | RImport (Id 'KImport) | RObservation (Id 'KObservation)
  | RFact (Id 'KFact) | RPolicy PolicyRef | RDecision (Id 'KDecision)
  | RJournal (Id 'KJournal) | RLine LineRef | RClearing (Id 'KClearing)
  | RReconciliation (Id 'KReconciliation) | RClose (Id 'KClose)
  | RReport (Id 'KReport) | RFigure FigureRef | RAccount (Id 'KAccount)
  | RResource (Id 'KResource)

data RelationKind
  = EvidencedBy | ObservedFrom | Identifies | DerivedFrom | Recognizes | Measures
  | Settles | Allocates | Clears | ReconcilesWith | Reverses | Corrects
  | Supersedes | ContributesTo
```

関係種別は要件定義書 9.2 の 14 種をそのまま型にする。各関係の所有者と向きは 6.13.1 で定める。


## 5.6. 検証結果

```haskell
data CheckStatus = Passed | Info | Warning | Error | NotChecked | NotApplicable   -- DEC-014
data CheckResult = CheckResult
  { checkId  :: CheckId          -- CHK-*（第7章）
  , status   :: CheckStatus
  , scope    :: Scope            -- 対象期間・対象科目・対象資料（FR-CLS-005）
  , findings :: [Finding] }      -- 個々の該当事項（対象の EntityRef と説明）
```

`NotChecked` は検証を実行していないこと、`NotApplicable` は検証対象が存在しないことを表し、どちらも `Passed` と別に表示する（21.3, AC-048）。要件定義書 21.3 の「正常・警告・不整合・未検証・対象外」は、それぞれ Passed・Warning・Error・NotChecked・NotApplicable に対応し、Info は表示のみの事項を表す。総合点や進捗率は算出しない（UX-016）。


## 5.7. ドメインエラーと通知

```haskell
data DomainError = DomainError
  { code    :: ErrorCode         -- E-<CTX>-<NNN>（付録D）
  , subject :: [EntityRef]       -- 原因となった情報
  , detail  :: ErrorDetail       -- エラー種別ごとの構造化データ（金額差等）
  }
```

`DomainError` は 3.5 の三分類のうち業務上の失敗だけを表す。ファイル・Git 等の失敗（`InfrastructureError`）や実行時例外をこの型に入れない。

ドメインはエラーを構造化データとして返し、文言を持たない。文言・解決方法の案内は Interface 層が `ErrorCode` と `ErrorDetail` から生成する（UX-012, 11.5）。テストはエラーコードと詳細データで判定し、文言には依存しない。


# 6. ドメインモデル

各節は「集約と状態」「不変条件」「コマンドとイベント」「照会」「テスト観点」の順に記す。不変条件の ID はテスト名に含める（13.9）。

## 6.1. Book（帳簿・勘定科目）

### 6.1.1. Book 集約

```haskell
data Book = Book
  { bookId :: Id 'KBook, name :: Text
  , entity :: Entity                  -- 会計主体名と種別（SoleProprietor | Corporation | Individual）
  , functionalCurrency :: Currency
  , defaultPolicy :: PolicyId
  , settings :: Map SettingKey SettingValue }   -- 変更は履歴付き（イベント列が履歴）
```

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| B1 | 帳簿 ID は作成時に決まり、すべての Tx ファイルに記録される。他の帳簿 ID を持つ Tx は読込時に拒否する。 | FR-BOOK-002, INV-016 |
| B2 | 機能通貨は最初の転記以降に変更できない。 | FR-BOOK-003 |
| B3 | 会計処理に影響する設定の変更は理由を必須とし、変更前後の値と記録日時をイベントとして残す。過去の確定記録・確定報告は再計算しない。 | FR-BOOK-003 |

コマンド：`CreateBook`（帳簿、会計年度、月次期間、標準勘定科目、既定方針を一つの Tx で作成）、`ChangeBookSetting { key, value, reason }`。

### 6.1.2. Account 集約

勘定科目は、IFRS の財務諸表の要素を根とする木構造とする（DEC-010）。

```
要素（根・集計）        資産 / 負債 / 資本 / 収益 / 費用
  └ 表示区分（集計）    流動資産、営業債権及びその他の債権、有形固定資産 …
      └ 転記科目（葉）  普通預金、売掛金、工具器具備品 …
```

```haskell
data Account = Account
  { accountId :: Id 'KAccount, code :: AccountCode, name :: Text
  , element :: Element                  -- Asset | Liability | Equity | Income | Expense。根で決まり子は継承
  , parent :: Maybe (Id 'KAccount)      -- 根以外は必須
  , postable :: Bool                    -- 転記科目（葉）か、集計科目か
  , contra :: Bool                      -- 控除科目（減価償却累計額、事業主貸）
  , openItem :: Bool                    -- 未消込明細として管理する（売掛金・未払金等）
  , reconcilable :: Bool                -- 外部明細と照合する（預金等）
  , status :: Active | Inactive Reason }

normalSide :: Account -> Side          -- element と contra から導出。保存しない
```

財務報告上の分類（FR-ACC-001）は、転記科目が属する集計科目で表す。分類を変えることは親を付け替えることである。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| A1 | 科目コードは帳簿内で一意（無効化済み科目を含む）。 | FR-ACC-001 |
| A2 | 根は 5 つの要素だけで、それ以外の科目は親を持つ。親子関係は循環せず、子の `element` は親と一致する。 | FR-ACC-001, FR-ACC-002 |
| A3 | 明細を持てるのは `postable` な科目だけ。子を持つ科目は `postable` にできない。 | FR-JNL-005 |
| A4 | 仕訳から参照されるのは `accountId` であり、名称・コードの変更や親の付替えは過去の仕訳の参照を変えない。 | FR-ACC-003 |
| A5 | 確定仕訳から参照された科目の `element`・`contra`・`postable` は変更できない（残高の意味が変わるため）。親の付替え（分類の変更）は、同じ要素の中で理由を付けて行える。要素を変えたい場合は、新しい科目の作成と振替仕訳を案内する。 | FR-ACC-003 |
| A6 | 削除コマンドは存在しない。無効化のみ可能。残高が 0 でない科目、未消込明細が残る科目は無効化できない。 | FR-ACC-004 |
| A7 | `openItem` は未消込明細が残っている間は解除できない。 | FR-OPN-008 |

コマンド：`AddAccount`、`RenameAccount { reason }`、`MoveAccount { parent, reason }`、`DeactivateAccount { reason }`、`ReactivateAccount { reason }`。

親の付替えは以後に計算する報告に反映される。確定報告は当時の計算結果を保存しているため変わらない（6.12.3）。

照会：`accountSummary :: Id 'KAccount -> Day -> BookState -> AccountSummary`。現在残高、指定日残高、構成仕訳、増減、関連する経済的事実・会計判断、未消込明細を返す（FR-ACC-005）。実体は Ledger・Clearing・Traceability の照会の組合せである。集計科目を指定した場合は、配下の転記科目の合計を返す。

### 6.1.3. テスト観点

- 名称変更後も過去仕訳が同じ科目を参照し、残高が変わらない（FR-ACC-003）。
- 無効化した科目への転記が `E-JNL-004` で拒否される（FR-JNL-005, AC-004）。
- 残高のある科目の無効化が拒否される（A6）。
- 集計科目への転記が拒否される（A3）。親の付替え後、報告の表示行だけが変わり残高は変わらない（A4, A5）。
- 異なる帳簿 ID の Tx を含む帳簿の読込が拒否される（B1, INV-016）。


## 6.2. Period（会計年度・会計期間）

```haskell
data FiscalYear = FiscalYear
  { fyId :: FiscalYearId, start :: Day, end :: Day
  , periods :: NonEmpty Period }            -- 月次期間。開始日から1か月ごとに生成
data Period = Period { periodId :: PeriodId, start :: Day, end :: Day }

periodStatus :: PeriodId -> BookState -> PeriodStatus   -- Open | Closed (Id 'KClose)。締め記録から導出
periodOf     :: Day -> BookState -> Maybe Period
```

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| PR1 | 会計年度は互いに重複せず、隙間なく連続する。各年度の月次期間は年度を重複なく分割する。 | FR-PRD-001, FR-PRD-002, FR-PRD-004 |
| PR2 | 期間の状態は締め記録（6.11）からのみ導出する。期間自体に可変の状態フィールドを持たない。 | FR-PRD-003 |
| PR3 | どの会計年度にも属さない日付への転記は拒否する（`E-PRD-002`）。 | FR-JNL-006 |

コマンド：`AddFiscalYear`（次年度を追加。年度確定時に自動で追加する）。

年度末の繰越（7.4「次年度への繰越」）：決算振替仕訳を生成しない。損益科目の残高は会計年度の範囲で集計し、前年度までの損益累計は貸借対照表上で「繰越利益（導出）」として表示する（6.12.2）。これにより、決算振替の重複（FR-CLS-015）が構造上発生しない。


## 6.3. Evidence（証憑）

### 6.3.1. Evidence 集約

```haskell
data Evidence = Evidence
  { evidenceId :: Id 'KEvidence
  , contentHash :: Sha256, size :: Integer, mediaType :: Text, originalName :: Text
  , kind :: EvidenceKind       -- Invoice | Receipt | Contract | BankStatement | CardStatement | Other
  , issuedOn :: Maybe Day, issuer :: Maybe Text, note :: Maybe Text
  , status :: Active | Superseded (Id 'KEvidence) Reason | Withdrawn Reason }
```

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| E1 | 同一ハッシュの証憑は帳簿内に一つ。再登録は `E-EVD-001 DuplicateEvidence { existing }` を返す。 | FR-EVD-002 |
| E2 | 証憑の内容ファイルは置換できない。訂正版は新しい証憑として登録し、`Supersedes` で旧証憑と関係付ける。 | FR-EVD-006 |
| E3 | 誤登録の証憑は `Withdrawn` にできるが、既存の関連付けとファイルは残る。グラフ上は取下げ済みと表示する。 | FR-EVD-006 |
| E4 | 証憑の完全性（ファイルの存在とハッシュ一致）はイベントとして保存しない。検証時に毎回確認する。 | FR-EVD-003, FR-EVD-008 |

コマンド：`RegisterEvidence`（ハッシュ等のファイル事実は Infrastructure が計算して渡す）、`SupersedeEvidence { old, new, reason }`、`WithdrawEvidence { reason }`。

### 6.3.2. 関連付け（EvidenceLink）

```haskell
data EvidenceLink = EvidenceLink
  { linkId :: Id 'KLink, subject :: EntityRef, evidence :: Id 'KEvidence
  , note :: Maybe Text, status :: Active | Revoked Reason }
```

- 一つの証憑を複数の対象に、一つの対象に複数の証憑を関連付けられる（FR-EVD-004）。
- 対象は経済的事実、会計判断、仕訳、期首残高、照合、経済的資源のいずれか。
- 関連付けの取消は `Revoked` として残す（FR-TRC-005）。

### 6.3.3. 証憑の充足状態（DEC-015）

```haskell
data EvidenceWaiver = EvidenceWaiver
  { subject :: EntityRef
  , kind :: NotRequired      -- 証憑が不要と判断した
          | Unobtainable     -- 調査の結果、取得できない・存在しない
  , reason :: Reason, status :: Active | Revoked Reason }

evidenceStatus :: EntityRef -> BookState -> EvidenceStatus
data EvidenceStatus = Evidenced [Id 'KEvidence]
                    | Waived EvidenceWaiver
                    | Missing                 -- 未登録（未調査）
                    | NotApplicable           -- 証憑要求の対象外
```

証憑要求の対象（方針で定義。既定値は付録B）：確定した手動記録の経済的事実、期首残高仕訳、手動仕訳。取込由来の経済的事実は、取込元 CSV（取込時に自動で証憑登録される）を証憑とみなす。

`Missing`（未登録）と `Waived Unobtainable`（調査の結果存在しない）と `Waived NotRequired`（不要）を区別する（FR-EVD-007, FR-TRC-025）。システムは存在しない証憑を補完しない（3.3）。

### 6.3.4. 完全性の検証

```haskell
data FileStatus = Intact | Missing | Altered Sha256 | Redacted | NotHashed
checkEvidence :: Map (Id 'KEvidence) FileStatus -> BookState -> [CheckResult]
```

ファイルの読取とハッシュ計算は Infrastructure が行い、結果を `FileStatus` としてドメインへ渡す。`owl status` は存在確認のみを行い、ハッシュ照合は `owl check` / `owl evidence verify` で行う。ハッシュ照合を行っていない証憑は `NotHashed` とし、検証結果は Not Checked と表示する（FR-EVD-008, AC-048, 12.4）。

### 6.3.5. テスト観点

- 同一ファイルの二重登録で既存 ID が返る（E1）。
- ファイル改変・削除が `Altered` / `Missing` として検出される（AC-053）。
- 証憑が関連付けられた記録が存在するだけでは、ファイル存在を確認済みとしない（FR-EVD-008）。
- 不要宣言・取得不能宣言・未登録が区別される（FR-EVD-007）。


## 6.4. Ingestion & Matching（取込・同一性判定）

### 6.4.1. 基本規則

**観測情報から仕訳を直接生成しない。** 観測情報 → 経済的事実 → 会計判断 → 仕訳 の経路を必ず経る（FR-IMP-002, 3.2）。単純な取引のための一括操作（10.1）も、内部ではこの 3 つの記録を個別に作成する。

### 6.4.2. ImportBatch と Observation

```haskell
data ImportBatch = ImportBatch
  { importId :: Id 'KImport
  , source :: Id 'KEvidence           -- 取込元 CSV は自動で証憑登録する（kind = BankStatement 等）
  , profile :: ProfileRef             -- プロファイル名＋版（取込条件の再現。FR-IMP-003）
  , targetAccount :: Id 'KAccount     -- 明細の対象口座（例：普通預金）
  , coverage :: Coverage              -- 明細が対象とする期間（宣言値 or 明細日付の最小〜最大で推定）
  , result :: ImportResult }

data ImportResult = ImportResult
  { read, accepted, duplicates, needsReview, failed :: Int
  , errors :: [RowError] }            -- 行番号、原文セル、理由。黙って捨てない（FR-IMP-007）

data Observation = Observation
  { obsId :: Id 'KObservation, batch :: Id 'KImport, rowNo :: Int
  , raw :: [Text]                     -- 元の行のセル（原文を保持。FR-IMP-002）
  , normalized :: NormalizedRow       -- date, amount（符号付き）, description, counterparty?, reference?, balance?
  , fingerprint :: Sha256
  , resolution :: Resolution
  , rejected :: Set (Id 'KFact) }     -- 利用者が拒否した候補。再提示しない

data Resolution
  = Unresolved
  | Duplicate (Id 'KObservation) DuplicateBasis
  | Identified (Id 'KFact) MatchBasis Actor
  | Ignored Reason                    -- 事業と無関係等。理由必須
```

**指紋**：`sha256(対象口座, 日付, 符号付き金額, 正規化した摘要, 残高?, k)`。`k` は同一ファイル内で前項目がすべて等しい行のうち何番目か（0 始まり）。同じ日に同額の取引が二件ある場合を区別するために使う。

### 6.4.3. 取込プロファイル（DEC-009）

```haskell
data ImportProfile = ImportProfile
  { name :: Text, version :: Int
  , encoding :: Utf8 | Cp932           -- 国内銀行の CSV は Shift_JIS 系が多いため
  , delimiter :: Char, headerRows :: Int
  , date :: (Column, DateFormat)       -- 例：yyyy/MM/dd
  , amount :: Signed Column | InOut { deposit :: Column, withdrawal :: Column }
  , amountFormat :: AmountFormat       -- 桁区切り、負号表記（-, △, 括弧）
  , description :: [Column], counterparty, reference, balance :: Maybe Column }

normalizeRow :: ImportProfile -> [Text] -> Either RowError NormalizedRow   -- 純粋関数
```

- 列は列名または列番号で指定できる（FR-IMP-004：列の順序・名称）。
- バイト列から文字列への変換（文字コード）とセル分割は Infrastructure が行い、日付・金額の解釈はドメインの `normalizeRow` が行う。日付・数値の解釈は OS の地域設定を使わない（NFR-PRT-003）。
- プロファイルはイベント（`ImportProfileDefined`）として帳簿に記録し、変更は新しい版になる。取込バッチは使用した版を参照する。

### 6.4.4. 重複の判定

| 区分 | 判定 | 処理 | 要件 |
| --- | --- | --- | --- |
| 取込処理の重複 | 同一ファイルハッシュかつ同一プロファイル版の取込が既に存在 | 何も記録せず `E-IMP-001 AlreadyImported { importId }` と前回結果を表示 | FR-IMP-005, FR-IMP-008, AC-007 |
| 明細の重複（確実） | 指紋が既存観測情報と一致し、かつ残高列を持つ | `Duplicate`（主体 = System）として記録し件数に計上 | FR-IMP-005 |
| 明細の重複（不確実） | 指紋が一致するが残高列を持たない | `Unresolved` とし、重複候補として確認を求める | FR-MAT-003 |
| 事実の重複 | 複数の観測情報が同一の経済的事実を表す | 自動判定しない。候補提示 → 利用者が `Identified` で同一事実へ関連付け | FR-MAT-001, FR-IMP-005 |

取込は一つの Tx で行う。途中で失敗した場合は何も記録されないため、再実行で増殖しない（FR-IMP-008, NFR-REL-003）。

### 6.4.5. 候補の提示（同一性判定）

```haskell
candidates :: Id 'KObservation -> BookState -> [Candidate]
data Candidate = Candidate { target :: EntityRef, reasons :: [MatchReason] }
data MatchReason = AmountEqual | DateWithin Int | ReferenceEqual Text
                 | CounterpartySimilar [Text] | DescriptionSimilar [Text]
```

- 候補は経済的事実（未関連付け）と他の観測情報から探す。理由の一覧を必ず付ける（FR-MAT-002, UX-017）。
- 数値の総合点で並べ替えるが、総合点は表示しない。理由を表示する。
- 金額と日付が一致するだけでは確定しない。同一性判定は自動確定しない（FR-MAT-003, DEC-016）。

### 6.4.6. 不変条件・コマンド

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| I1 | 観測情報は削除・変更されない。変わるのは `resolution` のみで、その変更履歴はイベント列に残る。 | FR-IMP-002, FR-MAT-005 |
| I2 | `Identified` の対象は存在し、取消（Retracted）されていない経済的事実である。 | FR-TRC-006 |
| I3 | 取込結果の件数は `read = accepted + duplicates + needsReview + failed` を満たす。 | FR-IMP-006 |
| I4 | 失敗行は `errors` に必ず記録される。 | FR-IMP-007 |

コマンド：`DefineImportProfile`, `ImportStatement { evidence, profile, account, coverage?, rows :: [Either RowError [Text]] }`, `IdentifyObservation { obs, fact }`, `RejectCandidate`, `MarkDuplicate { reason }`, `IgnoreObservation { reason }`, `UnresolveObservation { reason }`。

`UnresolveObservation`（関連付けの訂正）は、関連先の事実に確定仕訳がある場合、影響確認（10.2）で関連する判断・仕訳を表示する。仕訳は変更しない（FR-MAT-005）。

未解決の観測情報は `CHK-OBS-01` / `CHK-OBS-02` として状態表示と締め準備に反映する（FR-MAT-006）。


## 6.5. Fact（経済的事実）

### 6.5.1. BusinessEvent 集約

```haskell
data BusinessEvent = BusinessEvent
  { factId :: Id 'KFact
  , revisions :: NonEmpty Revision      -- 先頭が最新。確定後の変更は改訂として追加
  , origin :: Observed (NonEmpty (Id 'KObservation)) | Manual Reason
  , status :: Draft | Confirmed | Retracted Reason }

data Revision = Revision { revNo :: Int, content :: FactContent, reason :: Maybe Reason }

data FactContent = FactContent
  { kind :: FactKind, dates :: FactDates, description :: Text
  , counterparty :: Maybe Text, amount :: Money
  , items :: [Text]                     -- 対象となる物品・サービス
  , contract :: Maybe Text }

data FactKind
  = Sale | Purchase | Receipt | Payment | ResourceAcquisition | ResourceDisposal
  | Borrowing | Repayment | Transfer | CapitalContribution
  | OwnerContribution | OwnerDrawing | Return | Refund | OtherFact Text
```

`FactKind` は FR-EVT-004 の 14 種を網羅する。勘定科目・仕訳を持たない（FR-EVT-002, 3.2）。記録者・記録日時は Tx ヘッダから得る（FR-EVT-001）。

### 6.5.2. 事実間の関係（FactLink）

```haskell
data FactLink = FactLink
  { linkId :: Id 'KLink, from, to :: Id 'KFact
  , kind :: Settles | Returns | Refunds | RelatedTo
  , amount :: Maybe Money, status :: Active | Revoked Reason }
```

例：「代金の支払い」 `Settles` 「機材の取得」（FR-EVT-005）。会計上の消込（6.9）とは別物であり、事実の関係を記録する。

### 6.5.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| F1 | 下書きは自由に編集・破棄できる。確定後の変更は理由付きの改訂のみ。 | 3.5, FR-EVT-007 |
| F2 | 改訂は過去の版を消さない。各版はいずれかの Tx で記録された内容として残る。 | FR-EVT-007 |
| F3 | 改訂は確定仕訳を変更しない。改訂前の版に基づく会計判断は「要再判断（Stale）」として導出される。 | FR-EVT-008 |
| F4 | 記録の誤り（実際には起きていない）は `Retracted` とする。返品・返金など現実に起きた取消は新しい事実（`Return`, `Refund`）として記録する。両者を混同しない。 | FR-COR-010 |
| F5 | 取消済みの事実を新しい会計判断の対象にできない。取消済み事実に確定判断・確定仕訳が残る場合は `CHK-DEC-02` で警告する。 | FR-TRC-007 |
| F6 | 手動記録は記録理由を必須とする。 | FR-EVT-003 |

コマンド：`RecordFact`（Draft または Confirmed）、`EditDraftFact`, `DiscardDraftFact`, `ConfirmFact`, `ReviseFact { content, reason }`, `RetractFact { reason }`, `LinkFacts`, `RevokeFactLink { reason }`。

会計処理を伴わない事実（FR-EVT-009）：仕訳を作らないことを `NonRecognition` の会計判断として記録する（6.7）。「判断がまだない」と「仕訳を作らないと判断した」を区別できる。


## 6.6. Policy（会計方針）

```haskell
data AccountingPolicy = AccountingPolicy
  { policyId :: PolicyId                 -- 例："owl-jp-ifrs-oriented"
  , versions :: NonEmpty PolicyVersion }

data PolicyVersion = PolicyVersion
  { version :: Int, effectiveFrom :: Day
  , framework :: FrameworkRef            -- 参照基準名と準拠主張の有無（常に NotClaimed）
  , rounding :: RoundingMode
  , capitalizationThreshold :: Money     -- 資産計上の重要性基準
  , measurementBasis :: MeasurementBasis -- 取得原価（DEC-011）
  , references :: Map Treatment [StandardRef] -- 処理区分ごとに参照した IFRS の基準（DEC-012）
  , depreciation :: DepreciationDefaults -- 既定の償却方法（6.15）
  , rules :: [DecisionRule]              -- 判断規則（6.7.5。P1）
  , supported :: Set Treatment           -- 本方針がシステムとして対応する処理区分
  , evidenceRule :: EvidenceRule         -- 証憑要求の対象（6.3.3）
  , reason :: Reason }

data PolicyRef = PolicyRef PolicyId Int   -- 表示："owl-jp-ifrs-oriented@1"
applicablePolicy :: Day -> BookState -> Maybe PolicyRef
```

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| PO1 | 版番号は 1 から連続し、`effectiveFrom` は版の順に厳密に増加する。 | FR-POL-003, FR-POL-004 |
| PO2 | 新しい版の `effectiveFrom` は、最後に締めた期間の末日より後でなければならない（締め済み期間へ遡及しない）。 | FR-BOOK-003, FR-POL-004 |
| PO3 | 任意の日付に適用される版は高々一つ。 | FR-POL-004 |
| PO4 | 版は変更できない。変更は理由付きの新しい版の採用で行う。 | FR-POL-003, FR-POL-005 |
| PO5 | `framework` は Full IFRS を参照基準とし、準拠を主張しない（`NotClaimed`）。報告書には「IFRS を参照した処理であり、IFRS 準拠の財務諸表ではない」と表示する。 | 4.3, DEC-012 |

コマンド：`AdoptPolicyVersion { policyId, content, effectiveFrom, reason }`。

方針外の処理（FR-POL-006）：判断の処理区分が適用版の `supported` に含まれない場合、その判断は `manual = True`（手動判断）として記録され、表示上も手動判断であることを示す（6.7）。

既定方針の内容は付録B に定める。


## 6.7. Decision（会計判断）

### 6.7.1. AccountingDecision 集約

```haskell
data AccountingDecision = AccountingDecision
  { decisionId :: Id 'KDecision
  , subjects :: NonEmpty EntityRef            -- 主に経済的事実。複数可（FR-DEC-002）
  , basedOn :: Map (Id 'KFact) Int            -- 判断時点の各事実の版番号
  , kind :: DecisionKind
  , treatment :: Treatment
  , outcome :: Outcome
  , basis :: Basis
  , actor :: Actor
  , decidedOn :: Day                          -- 判断日
  , effectiveOn :: Day                        -- 判断の適用時点（会計日）
  , manual :: Bool                            -- 方針外の処理（FR-POL-006）
  , status :: Proposed | Confirmed | Superseded (Id 'KDecision) | Withdrawn Reason }

data DecisionKind = Recognition | NonRecognition | Measurement | Classification
                  | Estimate | Settlement

data Treatment                                  -- 処理区分。方針の supported と照合する
  = Expense | CapitalizePPE | RecognizePayable | RecognizeReceivable | RecognizeRevenue
  | SettleOpenItem | TransferFunds | OwnerEquity | Borrow | Repay
  | NoEntry | Depreciate | OtherTreatment Text

data Outcome
  = Postings (NonEmpty ProposedLine)           -- 生成すべき仕訳明細
  | NoPosting { revisitWhen :: Maybe Text }     -- 認識しない（FR-DEC-004）

data Basis = Basis
  { reason :: Reason                            -- 定型処理では既定理由（後述）
  , inputs :: [(Text, Text)]                    -- 判断に使用した情報
  , policy :: Maybe PolicyRef                   -- 適用した方針と版
  , estimates :: [Estimate]                     -- 名称、値、単位、前提条件、適用時点
  , calculation :: Maybe Calculation }          -- 測定の算定根拠（FR-DEC-005, FR-TRC-014）

data Calculation = Calculation
  { method :: Text, inputs :: [(Text, Rational)]
  , steps :: [Text], result :: Money, rounding :: Maybe RoundingTrace }
```

### 6.7.2. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| D1 | 確定した判断は変更できない。変更は理由付きの新しい判断による `Supersede` で行い、旧判断は `Superseded` になる。 | FR-DEC-009, 3.5 |
| D2 | 改訂の連鎖は循環せず、一つの判断の後継は高々一つ。 | FR-TRC-007 |
| D3 | `Postings` の明細は確定時に仕訳と同じ検証（貸借一致・通貨・科目）を満たす。 | FR-JNL-003 |
| D4 | `policy` は `effectiveOn` に適用される版でなければならない（自動設定する）。 | FR-DEC-001, FR-POL-004 |
| D5 | `treatment` が適用版の `supported` に含まれない場合、`manual = True` と理由の明示がなければ確定できない。 | FR-POL-006 |
| D6 | 対象は存在し、取消されていない。 | FR-TRC-006 |
| D7 | 提案（Proposed）と確定（Confirmed）を区別する。仕訳の生成元にできるのは確定判断のみ。 | FR-DEC-007, AC-010 |
| D8 | `NonRecognition` は理由を必須とする。 | FR-DEC-004 |
| D9 | 規則による自動確定（P1）では `actor = Rule ruleRef` を記録する。 | FR-DEC-008, UX-017 |

**定型処理の既定理由**（UX-018）：処理区分が適用方針の `supported` に含まれ、`NonRecognition`・手動判断・改訂のいずれでもない場合に限り、理由の入力を省略できる。このとき理由は `"Routine treatment under <policy>@<version>: <treatment>"` として記録され、表示上も既定理由であることが分かる。

**処理区分の推定**：明細から処理区分を推定する純粋関数 `inferTreatment :: NonEmpty ProposedLine -> Account.State -> Treatment` を用意する（例：借方が費用科目なら `Expense`、借方が非流動資産なら `CapitalizePPE`）。推定結果は確定前に表示し、利用者が上書きできる（UX-017）。

### 6.7.3. コマンドとイベント

| コマンド | 生成するイベント | 備考 |
| --- | --- | --- |
| `ProposeDecision` | `DecisionProposed` | 提案（P1 の自動提案もこの形で記録） |
| `ConfirmDecision` | `DecisionConfirmed` ＋（`Postings` の場合）`JournalDrafted` | 仕訳下書きを同じ Tx で生成。`--post` 指定時は `JournalPosted` も |
| `RecordDecision` | `DecisionProposed` ＋ `DecisionConfirmed` ＋ … | 提案と確定を一度に |
| `WithdrawProposal` | `DecisionProposalWithdrawn` | 提案の取下げ |
| `SupersedeDecision` | `DecisionProposed`, `DecisionConfirmed`, `DecisionSuperseded` | 旧判断は残る |

仕訳の生成元の関係（FR-JNL-010）：一つの判断から複数の仕訳（例：取得時と後日の振替）を、複数の判断から一つの仕訳を生成できる。仕訳側が `NonEmpty (Id 'KDecision)` を持つ。

### 6.7.4. 照会

```haskell
decisionHistory :: Id 'KDecision -> BookState -> [AccountingDecision]  -- 改訂の連鎖（FR-DEC-011）
staleDecisions  :: BookState -> [(Id 'KDecision, StaleReason)]
  -- 対象事実の改訂（basedOn < 現行版）、対象事実の取消、方針外処理の未確認 等（FR-EVT-008）
supersedeImpact :: Id 'KDecision -> BookState -> Impact                 -- FR-DEC-010（10.2）
explainDecision :: Id 'KDecision -> BookState -> Explanation            -- FR-TRC-013
```

`explainDecision` は FR-TRC-013 の 7 つの問い（何を・なぜ・何を根拠に・どの方針で・どの見積りで・誰が・後から変更されたか）にそれぞれ対応する項目を返す。

### 6.7.5. 判断規則（DEC-016、P1）

REQ-CHG-002（FR-DEC-013）により、会計判断を記録・検証・説明できることは P0、会計判断そのものの自動化は P1 とする。組込みの決定論的な計算（定額法の償却、6.15.2）は P0 であり、本節の判断規則とは別物である。組込み計算による判断の主体は `System`（計算の種類と OWL の計算仕様の版）とし、`Calculation` で計算条件・方法・方針を残す。

以下は P1 の利用者定義の判断規則である。汎用的なルールエンジン（任意の式・スクリプトの評価）は作らず、条件と雛形の宣言だけを扱う（P3 の除外対象）。

```haskell
data DecisionRule = DecisionRule
  { ruleId :: Text, ruleVersion :: Int
  , when :: RuleCondition        -- 事実の種類、取引先、摘要の部分一致、金額範囲、観測元口座
  , propose :: RuleOutcome        -- 処理区分と明細の雛形（金額は事実の金額から決まる）
  , autoConfirm :: Bool }         -- 利用者が明示的に有効化した場合のみ True

applyRules :: PolicyVersion -> BusinessEvent -> [ProposedDecision]   -- 純粋・決定論的
```

- 規則は会計方針の版の一部であり、規則の追加・変更は方針の新しい版になる（PO4）。どの判断がどの規則の何版で作られたかを `actor = Rule` で記録する（FR-DEC-008, UX-017）。
- 同じ入力に複数の規則が当てはまる場合は提案を作らず、利用者に選ばせる（決定論と説明可能性のため）。
- `autoConfirm` の規則による判断は確定まで行う（定型処理）。転記は行わず、利用者の `owl post` を待つ。
- 規則は処理区分が方針の `supported` に含まれる場合に限る（手動判断を自動化しない）。
- 同一性判定と消込には規則による自動確定を適用しない（FR-MAT-003, FR-CLR-008）。

### 6.7.6. テスト観点

- 確定判断の内容変更コマンドが存在しないこと、改訂で旧判断が残ること（D1, UC-008）。
- 方針外の処理区分が `manual` なしで拒否されること（D5）。
- 事実の改訂後、旧版に基づく判断が `staleDecisions` に現れること（F3）。
- 判断の改訂が確定仕訳を自動で取り消さないこと（FR-DEC-010）。


## 6.8. Ledger（仕訳・元帳）

### 6.8.1. JournalEntry 集約

```haskell
data JournalEntry = JournalEntry
  { entryId :: Id 'KJournal
  , kind :: Regular | Opening | Adjustment | Reversal | Correction
  , accountingDate :: Day                        -- 会計日
  , description :: Text
  , lines :: NonEmpty JournalLine
  , origin :: Origin
  , postingKey :: Maybe PostingKey
  , status :: Draft | Posted }                   -- 転記日時・主体は転記 Tx のヘッダから（FR-JNL-014）

data JournalLine = JournalLine
  { lineNo :: Int, account :: Id 'KAccount, side :: Debit | Credit
  , amount :: Positive
  , counterparty :: Maybe Text, dueDate :: Maybe Day, memo :: Maybe Text
  , resource :: Maybe (Id 'KResource) }          -- 固定資産台帳との結び付き（6.15）

data Origin
  = FromDecisions (NonEmpty (Id 'KDecision))     -- 判断から生成
  | Manual Reason [EntityRef]                    -- 手動仕訳。関連情報を任意で参照（FR-JNL-009）
  | ReversalOf (Id 'KJournal) Reason
  | CorrectionOf (Id 'KJournal) Reason [Id 'KDecision]
  | OpeningBalance                               -- 期首残高（証憑要求の対象）
```

確定仕訳は `Posted` 状態の `JournalEntry` であり、確定仕訳を作る関数は `post`（Posting モジュール）のみとする。

```haskell
post :: Period.State -> Account.State -> Ledger.State -> JournalEntry
     -> Either PostingError PostedEntry          -- PostedEntry の構成子は非公開
```

### 6.8.2. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| J1 | 確定仕訳は借方合計 = 貸方合計。 | FR-JNL-003, INV-001, AC-003 |
| J2 | 借方明細と貸方明細がそれぞれ 1 行以上あり、全明細の金額は正。 | FR-JNL-001, FR-JNL-002, FR-JNL-004 |
| J3 | 全明細の通貨は帳簿の機能通貨。 | FR-JNL-004, INV-017 |
| J4 | 全明細の科目が存在し、転記時点で有効。 | FR-JNL-005, INV-002, AC-004 |
| J5 | 会計日がいずれかの会計年度に属し、その期間が Open。 | FR-JNL-006, INV-005, AC-046 |
| J6 | 確定仕訳を変更・削除するコマンドは存在しない。 | FR-JNL-011, INV-004, AC-031 |
| J7 | 転記キーは、取消されていない確定仕訳の間で一意。 | FR-JNL-013, INV-008 |
| J8 | 取消の対象は確定済みかつ未取消の通常仕訳。取消仕訳そのものは取消できない（再計上は新しい仕訳で行う）。 | FR-COR-006, INV-007 |
| J9 | 取消仕訳は対象仕訳の全明細の貸借を反転したものと完全に一致する（金額・科目・取引先・期日）。 | FR-COR-001 |
| J10 | 有効な消込を持つ明細を含む仕訳は取消できない。同じコマンドで消込も取り消す場合（`--cascade`）のみ許可し、影響確認を必須とする。 | FR-CLR-014 |
| J11 | 期首残高仕訳は帳簿の最初の会計年度の初日付で、有効なものは高々一つ。 | FR-BOOK-004 |
| J12 | 下書きは自由に編集・破棄できる。下書きは残高・報告に含めない（`--include-drafts` の試算を除く）。 | 3.5, FR-RPT-012 |

### 6.8.3. 転記キーと重複転記の防止

| 生成元 | 転記キー |
| --- | --- |
| 会計判断から生成 | `dec:<decisionId>:<n>`（判断ごとの通し番号） |
| 決算整理（P1 の償却等） | `adj:<種別>:<対象>:<期間>`（例：`adj:dep:AST-…:2027-03`） |
| 期首残高 | `opening` |
| 手動仕訳 | なし |

手動仕訳には転記キーがないため、会計日・金額・科目の組が既存の確定仕訳と一致する場合は `E-JNL-009 PossibleDuplicate { entries }` で確認を求め、`acknowledgeDuplicates` に対象を明示した場合のみ転記する（FR-JNL-013：同一性が不明な場合は確認を求める）。

### 6.8.4. 仕訳の状態

FR-JNL-007 の三状態は次のように区別する。「検証済み」は保存する状態ではなく、下書きに対して検証を実行した結果として導出する。

| 表示 | 定義 |
| --- | --- |
| draft (invalid) | `Draft` かつ `validate` が違反を返す |
| draft (valid) | `Draft` かつ `validate` が違反を返さない |
| posted | `Posted` |

```haskell
validate :: BookState -> JournalEntry -> [Violation]   -- post と同じ検証を副作用なしで返す
```

### 6.8.5. 取消と訂正

| コマンド | 内容 | 要件 |
| --- | --- | --- |
| `Reverse { entry, date, reason }` | 反対仕訳を作成・転記する。`ReversalOf` を持つ。 | FR-COR-001, FR-COR-003, AC-032 |
| `Correct { entry, lines, date, reason, decisions }` | 反対仕訳と訂正仕訳を同じ Tx で作成・転記する。訂正仕訳は `CorrectionOf` を持つ。 | FR-COR-002 |

締め済み期間に属する仕訳の取消・訂正（FR-COR-009）：

- 反対仕訳・訂正仕訳の会計日は Open な期間でなければならない（J5）。
- 対象が締め済み期間にある場合、利用者は次のいずれかを選ぶ。
  1. **当期での訂正**：会計日を最初の Open 期間とし、仕訳に「前期間の訂正（対象期間）」を表示する。締め済み期間の確定状態は変わらない。
  2. **期間の再開**：期間を再開（6.11）してから当該期間内で訂正し、再度締める。
- いずれを選ぶかは CLI が両方の方法と影響を示し、利用者の明示的な指定を要する（`--date` または事前の `owl period reopen`）。

### 6.8.6. 元帳の照会

残高は保存しない。確定仕訳明細の畳み込みで毎回計算する（FR-LDG-005, DR-032）。

```haskell
balance      :: Id 'KAccount -> AsOf -> BookState -> Balance
ledgerOf     :: Id 'KAccount -> DateRange -> BookState -> [LedgerRow]   -- 増減と累計（FR-LDG-001, FR-RPT-002）
contributors :: Id 'KAccount -> AsOf -> BookState -> [(LineRef, Money)]  -- 残高の構成（FR-LDG-003）

data AsOf = AsOf { accountingDate :: Day, recordedAt :: TxRef }   -- 二つの時間軸（6.14.3）
data Balance = Balance { debit :: Money, credit :: Money, net :: Money, normalSide :: Side }
```

補助情報（FR-LDG-006）：仕訳明細の取引先、未消込明細（6.9）、経済的資源（6.15）で集計する照会を提供する。

### 6.8.7. 期首残高（FR-BOOK-004）

- 期首残高は `OpeningBalance` を由来とする一つの仕訳として登録する。差額がある場合は登録できない（J1）。
- 未消込明細管理の科目（未払金等）の期首残高は、取引先・期日を付けた明細ごとに登録でき、それぞれが未消込明細になる。
- 根拠資料は証憑として関連付ける。根拠がない場合は `Missing` として表示される（6.3.3）。
- 過去の個別取引を生成しない。

### 6.8.8. テスト観点

- 貸借不一致・通貨不一致・無効科目・締め済み期間・年度外日付の転記拒否（J1〜J5）。
- 二重取消の拒否（J8, 23.2）、取消後の純増減ゼロ（P-02, AC-032）。
- 同一判断からの再生成が転記キーで拒否される（J7, P-04）。
- 消込済み明細を含む仕訳の取消拒否と、`--cascade` による消込取消を含む取消（J10）。


## 6.9. Clearing（債権債務・消込）

### 6.9.1. 未消込明細（OpenItem：導出）

未消込明細は保存しない。`openItem = True` の科目に対する確定仕訳明細が、そのまま未消込明細になる。識別子は仕訳明細の `LineRef` とする（FR-OPN-001, FR-JNL-012）。

```haskell
data OpenItem = OpenItem
  { line :: LineRef, account :: Id 'KAccount
  , role :: Origination      -- 明細の貸借が科目の通常残高側（未払金の貸方＝発生）
          | Resolution       -- 反対側（未払金の借方＝支払等の解消）
  , original :: Positive, counterparty :: Maybe Text, dueDate :: Maybe Day
  , accountingDate :: Day }

openItems   :: OpenItemQuery -> AsOf -> BookState -> [OpenItemView]
data OpenItemView = OpenItemView
  { item :: OpenItem, cleared :: Money, remaining :: Money
  , state :: Open | PartiallyCleared | FullyCleared | Reversed
  , clearings :: [Id 'KClearing] }
```

- `cleared` は指定時点で有効な消込の充当額の合計。`remaining = original − cleared`（FR-OPN-003）。
- 状態は未決済・一部決済済み・全額決済済みを区別する（FR-OPN-004）。
- 取消された仕訳の明細と反対仕訳の明細は、どちらも `Reversed` として一覧から除く。両者の元帳上の効果は相殺されるため、補助元帳と元帳の整合は保たれる。
- 発生原因（FR-OPN-002）は明細 → 仕訳 → 会計判断 → 経済的事実 → 証憑の経路（6.13）で得る。
- 解消側の明細の `remaining` が「未充当金額」になる（FR-CLR-007）。決済額を無理に既存債務へ充当しない。

### 6.9.2. Clearing 集約

```haskell
data Clearing = Clearing
  { clearingId :: Id 'KClearing, account :: Id 'KAccount
  , appliedOn :: Day                               -- 消込の適用日（会計日）
  , allocations :: NonEmpty Allocation
  , memo :: Maybe Text
  , replaces :: Maybe (Id 'KClearing)              -- 訂正時の旧消込
  , status :: Active | Cancelled Reason }           -- 記録日時・主体は Tx から

data Allocation = Allocation
  { origination :: LineRef, resolution :: LineRef, amount :: Positive }
```

UC-006（一括決済）の表現：支払明細 P 一件に対し `[(A, P, 300000), (B, P, 200000), (C, P, 50000)]`。多対多（FR-CLR-004）は、複数の Allocation が同じ明細を共有することで表す。

### 6.9.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| C1 | 充当の両明細は確定済み・未取消で、消込の `account` と同じ科目に属し、`origination` は発生側、`resolution` は解消側。異なる科目（異なる業務上の意味）の明細を消し込まない。 | FR-TRC-007, FR-CLR-015 |
| C2 | 各明細について、有効な充当額の合計は当初金額以下（発生側・解消側の両方）。 | FR-CLR-006, INV-006, AC-014 |
| C3 | `appliedOn` は両明細の会計日以降。 | FR-TRC-007 |
| C4 | `appliedOn` は Open な期間に属する（締め済み期間の未消込状態を後から変えない）。 | INV-005, FR-OPN-007 |
| C5 | 取消は `Active` に対してのみ、理由を必須とする。取消は仕訳を作成・変更しない。 | FR-CLR-009, FR-CLR-013, AC-020 |
| C6 | 訂正は「旧消込の取消」と「`replaces` を持つ新しい消込」を同じ Tx で行う。 | FR-CLR-010, AC-019 |
| C7 | 消込は経済的な決済（支払仕訳の転記）とは別の記録であり、消込の記録によって仕訳は生成されない。 | FR-CLR-012, FR-CLR-013 |

取引先の不一致は拒否せず、`Notice` として利用者に示す。

### 6.9.4. 補助元帳と元帳の整合（FR-OPN-008）

`openItem` 科目について、`Σ（発生側 remaining）− Σ（解消側 remaining）` を通常残高側の符号で表したものは元帳残高と一致する。未消込明細はすべての明細から導出されるため構造上一致するが、外部改変を検出するため `CHK-INT-09` で常に検証する。管理対象外の金額は構造上生じない。

### 6.9.5. 集約をまたぐ訂正（J10, FR-CLR-014）

有効な消込がある仕訳の取消は、仕訳集約だけでも消込集約だけでも判断できない、集約をまたぐ整合性規則である。

| 責務 | 配置 |
| --- | --- |
| 有効な消込がある仕訳の取消を禁止する | Domain（仕訳の取消の判断そのものに組み込み、単独の `Reverse` からも迂回できない） |
| 消込を取り消した後に反対仕訳を作れるかを判断する | Domain（ドメインサービス `decideCorrection`） |
| 個々の消込の取消 | Clearing 集約 |
| 反対仕訳の生成 | 仕訳集約 |
| 必要な状態の読込、一連のイベントの原子的な保存 | Application（Correction ハンドラ）／Infrastructure（1 コマンド = 1 Tx） |
| 訂正の経緯の表示 | Query |

```haskell
data CorrectionCommand = ReverseWithClearings EntryId EntryId Day Reason   -- 利用者が明示的に要求したときだけ
data CorrectionEvents = CorrectionEvents { clearingEvents :: [ClearingEvent], journalEvents :: [JournalEvent] }

decideCorrection :: CorrectionContext -> CorrectionCommand -> LedgerState -> ClearingState
                 -> Either [CorrectionError] CorrectionEvents
```

判断の手順：対象仕訳の明細に充当している有効な消込を特定する → 各消込の取消を Clearing の `decide` で検証する → 取消後の仮の状態を作る → 仕訳の取消を仕訳の `decide` で検証する → すべて成功したときだけ全イベントを返す。どれか一つでも失敗すれば何も返さない。

- 単独の取消（`owl reverse JE`）は、有効な消込があれば拒否し、関係する消込と金額を示す。消込も含めて取り消すのは、利用者が明示した場合（`owl reverse JE --cancel-clearings --reason …`）だけで、実行前に取り消す消込・仕訳の一覧を示して確認を得る（UX-010）。
- 一つの消込が対象仕訳と無関係な充当を含む場合も、消込は全体として取り消される。その影響（無関係な充当が外れること）を確認画面と結果に明示する。
- 一つの訂正から生じたイベントは同じ Tx に記録され、Tx（相関 ID）で関連付けられる（9.2）。関連付けのためだけの集約は作らない。
- 集約の統合、Saga、非同期のイベントバスは使わない。

### 6.9.6. 照会

- `openItems`：科目・取引先・期日超過・指定時点で絞り込む（FR-OPN-005, FR-OPN-006, FR-OPN-007）。
- `clearingsOf :: LineRef -> AsOf -> BookState -> [ClearingView]`：発生明細から決済明細、決済明細から発生明細の双方向（FR-CLR-011, AC-015, AC-016）。
- 指定時点（会計日軸）では `appliedOn ≤ 指定日` の消込のみ、記録軸では指定 Tx までに記録され、かつその時点で取り消されていない消込のみを有効とする（FR-OPN-007, FR-GRP-010, AC-018）。
- 消込候補（P1, FR-CLR-008）：6.4.5 と同じ「理由付き候補」の形式で提示し、自動確定しない。

### 6.9.7. テスト観点

- UC-004/005：1,000,000 の発生、600,000 と 400,000 の決済、2027-02-28 時点の残高 400,000（AC-012, AC-017, AC-018）。
- UC-006：一括充当と、支払額を超える充当の拒否（AC-013, AC-014）。
- UC-007：消込の訂正後も旧消込が残り、仕訳件数が変わらない（AC-019, AC-020）。
- 任意の消込・取消の列に対し `0 ≤ remaining ≤ original`（P-03）。


## 6.10. Reconciliation（照合）

```haskell
data Reconciliation = Reconciliation
  { recId :: Id 'KReconciliation, account :: Id 'KAccount   -- reconcilable な科目のみ
  , sources :: [Id 'KImport]                               -- 照合に使う外部明細
  , coverage :: DateRange                                  -- 照合対象期間
  , statementBalance :: Maybe (Day, Money)                 -- 外部資料上の残高（CSV の残高列 or 入力＋証憑）
  , pairs :: [Pair]                                        -- 観測情報 ↔ 仕訳明細
  , justified :: [Justification]                           -- 正当な差異（FR-REC-006）
  , status :: Draft | Confirmed RecResult }

data Pair = Pair { obs :: Id 'KObservation, line :: LineRef, basis :: ViaTrace | ManualPair }
data Justification = Justification
  { target :: Either (Id 'KObservation) LineRef
  , kind :: TimingDifference | ExternalError | OtherDifference, reason :: Reason }
data RecResult = RecResult
  { ledgerBalance, statementBalance, difference :: Money
  , unmatchedObservations :: [Id 'KObservation], unmatchedLines :: [LineRef]
  , unexplained :: Money, coverageGaps :: [DateRange] }
```

**自動の対応付け**：観測情報 O が経済的事実 E に `Identified` で関連付けられ、E の確定判断から生成された確定仕訳に、照合科目への明細で O と同額・同方向のものが一つだけある場合、`ViaTrace` として対応付ける。候補が複数ある場合は利用者に選ばせる。追跡経路そのものが照合根拠になる（FR-REC-002）。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| R1 | 有効な照合の間で、同じ観測情報・同じ明細は高々一回しか対応付けられない。 | FR-REC-002 |
| R2 | 確定時に結果（残高、差異、未照合明細、説明されない差異、対象期間の欠落）を保存する。未解決事項があっても確定できるが、それらは記録され `CHK-REC-02` の対象になる。 | FR-REC-007 |
| R3 | 外部明細が対象期間の一部しかない場合、欠落期間を `coverageGaps` として記録し表示する。欠落がある照合を「全取引確認済み」と表示しない。 | FR-REC-010 |
| R4 | 照合と消込は別の集約・別の状態であり、一方の完了が他方の完了を意味しない。 | FR-REC-009 |

**陳腐化**（FR-REC-008）：確定後に、対象科目・対象期間の明細が追加・取消された場合、または対応付けた明細が取り消された場合、その照合を `Stale` として導出する（保存しない）。`CHK-REC-03` で警告する。

コマンド：`StartReconciliation`, `PairItems`, `UnpairItems`, `JustifyDifference`, `ConfirmReconciliation`（確定照合のやり直しは新しい照合を開始する）。


## 6.11. Closing（締め）

### 6.11.1. PeriodClose 集約

```haskell
data PeriodClose = PeriodClose
  { closeId :: Id 'KClose
  , target :: ClosePeriod PeriodId | CloseYear FiscalYearId
  , sequenceNo :: Int                       -- 同一期間の何回目の締めか（FR-CLS-018）
  , checks :: [CheckResult]                 -- 締め時点の検証結果の写し
  , acknowledgements :: [Ack]               -- 承認した警告・未検証項目と理由（FR-CLS-012）
  , policies :: [PolicyRef]                 -- 適用した方針（FR-CLS-014）
  , reports :: [Id 'KReport]                -- 同時に確定した試算表・貸借対照表・損益計算書
  , status :: Active | Reopened Reason }    -- 締め日時・主体は Tx から

data Ack = Ack { checkId :: CheckId, reason :: Reason }
```

締め Tx の追記後にコミットし、注釈付きの Git タグ `close/<期間>`（再締めは `close/<期間>-r<n>`、年度は `close/FY<年>`）を付ける（9.7）。タグのコミットから締め時点の帳簿状態を再現できる（FR-CLS-013, 6.14）。

### 6.11.2. 締めの手順（decide 内）

```
1. readiness ← evaluate(期間)                       -- 第7章の期間スコープ検証
2. Error が一つでもあれば                     → E-CLS-001 CloseBlocked { findings }   （FR-CLS-011, AC-044）
3. Warning・NotChecked で未承認のものがあれば → E-CLS-002 Unacknowledged { checks }（FR-CLS-012, AC-048）
4. 同じ期間が既に締め済み            → E-CLS-003 AlreadyClosed { closeId }    （FR-CLS-015）
5. 直前の期間が未締め                → E-CLS-004 PreviousPeriodOpen          （PR 順序）
6. PeriodClosed ＋ ReportFinalized ×3（TB/BS/PL）を一つの Tx として返す
（Application：Tx 追記の後、コミットと締めタグ。9.7）
```

全体が一つの Tx であるため、失敗・中断時に不完全な締め状態は残らない（FR-CLS-016, INV-014）。

年度の締め（`CloseYear`）は、年度内の全月次期間の締めを前提とし、次年度が存在しなければ `FiscalYearAdded` を同じ Tx に含める（7.4：次年度への繰越）。

### 6.11.3. 再開（DEC-023）

| ID | 規則 | 要件 |
| --- | --- | --- |
| CL1 | 再開は理由を必須とする。締め記録は削除されず `Reopened` になる。 | FR-CLS-017 |
| CL2 | 再開できるのは最後に締めた期間のみ（逆順）。年度が締め済みなら先に年度を再開する。締めタグは削除しない。 | DEC-023 |
| CL3 | 再締めは新しい締め記録（`sequenceNo + 1`）となり、以前の締め結果と区別できる。 | FR-CLS-018 |

### 6.11.4. 締めの意味の表示

締め完了時の表示には、「定義された検証条件を満たした（または理由付きで承認した）こと」を意味し、経済的事実の完全性・判断の正当性・法令準拠を保証しないことを明記する（FR-CLS-019）。

### 6.11.5. 未決済債権債務の扱い

正常な未決済債権債務（消込の不整合がないもの）は `CHK-OPN-01`（情報）であり、締めを妨げない（FR-CLS-004, AC-045）。消込の不整合（過剰消込、補助元帳不一致）は Error である。


## 6.12. Reporting（財務報告）

### 6.12.1. 計算

すべて純粋関数とする。

```haskell
data ReportSpec = ReportSpec
  { kind :: TrialBalance | BalanceSheet | IncomeStatement
  , range :: AsOfDay Day | During DateRange
  , basis :: PostedOnly | IncludingDrafts          -- 確定情報と試算の区別（FR-RPT-012）
  , at :: TxRef                                    -- 記録軸（6.14.3）
  , specVersion :: Int }                           -- 計算仕様の版（FR-RPT-017）

data Statement = Statement { header :: ReportHeader, figures :: [Figure] }
data Figure = Figure
  { figureRef :: FigureRef                         -- 報告種別＋表示行キー。追跡の起点（FR-TRC-020）
  , label :: Text, amount :: Money, children :: [Figure]
  , contributions :: [(LineRef, Money)] }          -- 寄与した明細と寄与額（FR-TRC-021）

data ReportHeader = ReportHeader
  { range, currency, status :: Final | Provisional | IncludesDrafts
  , ledger :: Text                                 -- 初期は "primary" のみ（4.2）
  , policies :: [PolicyRef], generatedAt :: TxRef
  , limitations :: [Limitation] }                  -- 例：IFRS 準拠主張なし、CF 計算書未対応、税務未対応

report :: ReportSpec -> BookState -> Statement
```

| 報告 | 定義 | 要件 |
| --- | --- | --- |
| 仕訳帳 | 確定仕訳を会計日・転記順で列挙 | FR-RPT-001 |
| 総勘定元帳 | `ledgerOf` | FR-RPT-002 |
| 試算表 | 科目ごとの借方合計・貸方合計・残高 | FR-RPT-003 |
| 貸借対照表 | 指定日時点の資産・負債・資本。資本に「当期純損益」と「繰越利益（導出）」を含む | FR-RPT-004 |
| 損益計算書 | 指定期間の収益・費用・損益 | FR-RPT-005 |
| キャッシュ・フロー計算書 | P1。未対応であることを `limitations` に示す | FR-RPT-006 |
| 資本変動 | P1。同上 | FR-RPT-007 |
| 補足情報 | 適用方針、対象期間の重要な判断・見積り・手動判断の一覧 | FR-RPT-008 |

### 6.12.2. 表示区分と繰越利益

- 表示区分は勘定科目の木（6.1.2, 付録A）で決まる。財務諸表の各行は集計科目であり、その下に転記科目が並ぶ。貸借対照表は要素「資産・負債・資本」の部分木を、損益計算書は要素「収益・費用」の部分木を、それぞれ木の順に集計する。
- 流動・非流動等の区分は、IAS 1 を参照した集計科目として標準科目体系に含める。利用者は集計科目の追加や親の付替えで表示を調整できる。
- 損益科目の残高は会計年度の範囲で集計する。前年度までの損益の累計は、貸借対照表の資本に「繰越利益（導出）」として表示する。決算振替仕訳は生成しない（6.2）。
- これにより、任意の状態で `資産 = 負債 + 資本`（導出行を含む）が成立する（P-09）。

### 6.12.3. 確定報告（FinalizedReport）

```haskell
data FinalizedReport = FinalizedReport
  { reportId :: Id 'KReport, spec :: ReportSpec      -- spec.at = 基準 Tx
  , figures :: [Figure]                              -- 当時の計算結果をそのまま保存
  , digest :: Sha256 }                               -- 正規化した figures のハッシュ
```

- `owl report … --finalize` または締め処理で作成する（FR-RPT-016）。
- 再現確認（FR-RPT-017）：基準 Tx まで再生し、同じ仕様で再計算した結果のハッシュを `digest` と比較する。一致すれば「再現済み」、計算仕様の版が異なり結果が変わった場合は「計算仕様の変更により相違」と表示する。保存した `figures` は常に表示できる。
- 同一の仕様・基準 Tx の確定報告は一つ（再実行は既存を返す）。

### 6.12.4. 比較と由来

- 比較表示（FR-RPT-014）：二つの `ReportSpec`（異なる期間）の結果を行キーで並べる。
- 由来（FR-RPT-015）：各 `Figure` の `contributions` を起点に会計グラフを探索する（6.13）。


## 6.13. Traceability（会計グラフ・由来・説明）

### 6.13.1. 関係の所有と向き

関係はグラフ専用のストアに保存しない。各集約が持つ参照から導出する（D3, 27.6）。向きは「派生側（後から生じた情報）→ 由来側（元になった情報）」に統一する。

| 関係 | from（派生側） | to（由来側） | 所有する集約・データ | 金額 | 適用時点 |
| --- | --- | --- | --- | --- | --- |
| EvidencedBy | 事実・判断・仕訳・照合 等 | 証憑 | EvidenceLink | — | — |
| ObservedFrom | 観測情報 | 取込（→ 取込元 CSV 証憑） | Observation | — | 取込 Tx |
| Identifies | 観測情報 | 経済的事実 | Observation.resolution | — | — |
| DerivedFrom | 仕訳 | 判断・事実・手動参照 | JournalEntry.origin | — | 会計日 |
| Recognizes | 判断（認識・非認識） | 経済的事実 | AccountingDecision | 判断金額 | effectiveOn |
| Measures | 判断（測定・見積り） | 経済的資源・事実 | AccountingDecision | 測定額 | effectiveOn |
| Settles | 事実（支払等） | 事実（購入等） | FactLink | 任意 | — |
| Allocates | 解消側明細 | 発生側明細 | Clearing.allocations | 充当額 | appliedOn |
| Clears | 消込 | 両明細 | Clearing | 合計 | appliedOn |
| ReconcilesWith | 観測情報 | 仕訳明細 | Reconciliation.pairs | 明細額 | 照合確定 Tx |
| Reverses | 反対仕訳 | 元仕訳 | JournalEntry.origin | — | 会計日 |
| Corrects | 訂正仕訳／事実の改訂／新消込 | 元の記録 | 各集約 | — | — |
| Supersedes | 新判断／新方針版／新証憑／再締め | 旧 | 各集約 | — | — |
| ContributesTo | 仕訳明細 | 報告の表示行 | Figure.contributions（計算時） | 寄与額 | 報告範囲 |

```haskell
data Edge = Edge
  { relation :: RelationKind, from, to :: EntityRef
  , amount :: Maybe Money, effectiveOn :: Maybe Day
  , recordedIn :: TxRef, endedIn :: Maybe TxRef }   -- 取消・取下げ・改訂で終了した Tx（FR-TRC-005）

edges :: BookState -> [Edge]                          -- 全関係の導出
```

### 6.13.2. 関係の妥当性

- 参照先の存在は decide で確認する。読込後は `CHK-INT-03` で再確認する（FR-TRC-006）。
- 循環の可否は関係ごとに定める（FR-TRC-007）：`Reverses`, `Corrects`, `Supersedes`, `DerivedFrom`, `Allocates`, `Settles` は自己参照と循環を禁止する（生成時に「既存の記録のみを参照できる」ことで構造上保証し、さらに検証する）。`RelatedTo`（FactLink）は対称関係であり循環の概念を持たない。

### 6.13.3. 探索

```haskell
data GraphQuery = GraphQuery
  { root :: EntityRef
  , direction :: Upstream | Downstream | Both      -- 由来方向／派生方向（FR-GRP-004）
  , depth :: Int, relations :: Maybe (Set RelationKind)
  , entityKinds :: Maybe (Set Kind), dateRange :: Maybe DateRange
  , limitPerNode :: Int, asOf :: AsOf }             -- FR-GRP-008, FR-GRP-010

explore :: GraphQuery -> BookState -> TraceTree

data TraceTree = Node EntityRef NodeSummary [(Edge, TraceTree)]
               | SeenAbove EntityRef                -- 既出ノードへの参照（FR-GRP-007）
               | Truncated Int                      -- 省略件数（FR-GRP-009）
```

- 会計グラフは一般に有向非巡回グラフ（DAG）であり木ではない。表示は木に展開し、二度目以降に現れるノードは `SeenAbove` として「↑ JE-… （上に表示）」と示す。同一の情報が別の情報に見えることを防ぐ（FR-GRP-007, AC-029）。
- 一つのノードからの関係が `limitPerNode` を超える場合は `Truncated n` として省略件数を示す。
- 過去時点（FR-GRP-010）：記録軸では指定 Tx までの前方部分を再生した状態で探索する。会計日軸では `effectiveOn` が指定日より後の関係を除く。現在の消込・訂正関係を過去に存在したかのように表示しない。
- 会計グラフは Tx 履歴（`owl log`）とは別の照会であり、Tx の前後関係を会計上の関係として表示しない（FR-GRP-011）。

### 6.13.4. 由来の状態（FR-TRC-025）

```haskell
provenance :: EntityRef -> BookState -> Provenance
data Provenance = Provenance { path :: [EntityRef], gaps :: [Gap] }
data Gap = NoDecision              -- 判断のない仕訳（手動仕訳で参照もない）
         | NoFact                  -- 事実のない判断
         | EvidenceMissing         -- 証憑未登録（未調査）
         | EvidenceUnobtainable    -- 調査の結果存在しない（宣言済み）
         | EvidenceFileMissing | EvidenceFileAltered | EvidenceNotChecked
```

由来の経路は「表示行 → 明細 → 仕訳 → 判断 → 事実 → 観測情報・証憑」を標準とし、経路が途切れる箇所を `Gap` として明示する（AC-030）。

### 6.13.5. 説明（explain）

```haskell
explainBalance  :: Id 'KAccount -> AsOf -> BookState -> Explanation
explainDecision :: Id 'KDecision -> BookState -> Explanation
explainFigure   :: FigureRef -> ReportSpec -> BookState -> Explanation
explainItem     :: LineRef -> AsOf -> BookState -> Explanation   -- 未消込明細：当初・充当・残額
```

`explainBalance` は寄与明細を由来（判断・処理区分）ごとにまとめ、各まとまりについて事実・判断・証憑・方針・計算（`Calculation`）を示し、最後に合計の計算式を示す（17.5）。


## 6.14. History（履歴・参照・差分）

帳簿の保存履歴は Git が管理する（DEC-007）。OWL は Git の参照をそのまま使い、独自の参照・タグ・履歴形式を持たない（29.1）。本コンテキストの責務は、Git から得た Tx 集合を会計上の意味で比較・説明することである。

### 6.14.1. 参照

| 参照 | 意味 | 生成 |
| --- | --- | --- |
| （指定なし） | 作業中の状態（未コミットの Tx を含む現在の帳簿） | — |
| `HEAD`、コミット ID、ブランチ名 | Git のコミット | `owl commit`（9.7）または利用者の Git 操作 |
| `close/2027-01`、`close/2027-01-r2`、`close/FY2027` | 締めを記録したコミットに付けた注釈付きタグ | 締め処理（6.11） |
| 利用者タグ（例：`filed-2027`） | Git のタグ | `owl tag`（`git tag -a` の薄い包み）または Git |
| `TX-…` | 作業中の状態のうち、指定した Tx までの前方部分 | 自動。確定報告の基準や影響確認で使う |

- 帳簿状態の保存（FR-VER-001）は `owl commit` による Git のコミットである。
- 重要な確定状態（FR-VER-003）は締めタグで識別する。確定報告は基準 Tx を持つ（6.12.3）。
- Git の参照（コミット・タグ）の過去状態は、そのコミットのツリーに含まれる Tx ファイルを Git オブジェクトから読んで再生する。作業ツリーの改変の影響を受けない（FR-HIS-003, FR-HIS-004）。

### 6.14.2. 変更履歴（log）

`owl log [ID]` は Tx 列から、対象・変更内容（イベント要約）・記録日時・主体・理由を列挙する（FR-HIS-001, FR-HIS-002）。ID を指定した場合は、その情報に関わる Tx だけを表示する。Tx が含まれるコミット（未コミットを含む）も併記する。

会計上の訂正履歴（`Reverses` / `Corrects` / `Supersedes` の関係、`owl trace`）、会計イベントの記録履歴（Tx 列、`owl log`）、保存の履歴（Git のコミット、`git log`）は別物として扱う。Git 上で Tx ファイルが削除・巻き戻されても、それを会計上の取消とはみなさず「記録の消失」として検出する（FR-HIS-005, 27.5, 7.2 CHK-INT-04）。

### 6.14.3. 二つの時間軸（FR-HIS-010〜012）

| 問い | 指定方法 | 計算 |
| --- | --- | --- |
| 現在把握している情報に基づく、昨年末の財務状態 | `--as-of 2026-12-31` | 作業中の状態の全 Tx を再生し、会計日 ≤ 2026-12-31 で集計 |
| 昨年末の締め時点で確定していた財務状態 | `--as-of 2026-12-31 --at close/FY2026` | 締めタグのコミットに含まれる Tx だけを再生し、同じ集計 |
| 指定した保存時点に存在した情報 | `--at <コミット・タグ>` | そのコミットの Tx を再生 |
| 指定日時点の消込状態 | `owl items --as-of D [--at REF]` | 6.9.5 |

### 6.14.4. 意味的差分（semantic diff）

```haskell
semanticDiff :: DiffScope -> (BookState, TxSet) -> (BookState, TxSet) -> SemanticDiff
data DiffScope = WholeBook | SamePeriod PeriodId   -- 同一期間の内容変更（FR-DIF-009）

data SemanticDiff = SemanticDiff
  { facts :: Changes (Id 'KFact)            -- 追加・改訂・取消（FR-DIF-002）
  , decisions :: Changes (Id 'KDecision)    -- 追加・改訂（FR-DIF-003）
  , journals :: Changes (Id 'KJournal)      -- 追加・取消・訂正（FR-DIF-004）
  , relations :: [EdgeChange]               -- 消込・照合・証憑関連付け等（FR-DIF-005）
  , balances :: [(Id 'KAccount, Money, Money)]        -- 科目別の前後残高（FR-DIF-006）
  , financial :: [(Element, Money, Money)]            -- 資産・負債・資本・収益・費用・損益（FR-DIF-007）
  , reasons :: Map EntityRef Reason          -- 変更理由（FR-DIF-008）
  , missing :: [Id 'KTx]                     -- 比較元にあり比較先にない Tx（記録の消失。取消ではない）
  , integrity :: [CheckResult] }             -- 比較先の状態の検証結果
```

- 比較対象 A・B は 6.14.1 の参照で指定する（B の既定は作業中の状態）。要件定義書 17.6 の `owl diff close/2027-01 HEAD` はそのまま有効である。
- 変更は「B にあって A にない Tx」のイベントを分類して得る。Tx は追記のみであるため通常は A ⊆ B である。A にあって B にない Tx は、会計上の取消ではなく `missing`（記録の消失）として別に表示する（FR-HIS-005）。
- 残高・財務の影響は、両状態で同じ集計（同じ会計日範囲）を行った結果の差である。
- `SamePeriod p` は「期間 p の財務情報が A から B の間にどう変わったか」（内容の変更）を示す。異なる期間どうしの比較は報告の比較表示（6.12.4）であり、差分とは区別する（FR-DIF-009）。
- 差分に表示される各項目は識別子を持ち、そこから `show` / `trace` / `graph` で探索できる（FR-DIF-010）。
- `owl commit` のコミットメッセージには、直前のコミットからの意味的差分の要約を使う（9.7）。

影響確認（10.2）は、現状態とコマンド適用後の仮状態の意味的差分として、同じ関数で計算する。


## 6.15. Asset Subledger（経済的資源・固定資産）

DEC-013・REQ-CHG-001 により、基本管理・定額法による償却額の自動計算と償却仕訳の生成・処分・見積り変更の履歴を初期リリース（P0）に含める。基準ごとの複数評価（FR-AST-004）、定額法以外の償却方法、減損・再評価、構成部分別償却、税務上の資産評価は P2 とする。

### 6.15.1. 集約

```haskell
data EconomicResource = EconomicResource         -- 現実の資源（FR-AST-001〜003）
  { resourceId :: Id 'KResource, name :: Text
  , acquiredOn :: Day, availableOn :: Maybe Day  -- 取得日と使用可能日の区別（FR-AST-006）
  , serial :: Maybe Text
  , acquisition :: [Id 'KFact], disposal :: Maybe (Id 'KFact) }

data AssetValuation = AssetValuation             -- 会計上の評価（FR-AST-002）
  { resource :: Id 'KResource
  , framework :: FrameworkRef                    -- 初期は帳簿の方針の参照基準のみ
  , recognition :: Id 'KDecision                 -- CapitalizePPE の確定判断（FR-AST-005）
  , accounts :: AssetAccounts                    -- 資産科目、減価償却累計額科目、減価償却費科目
  , estimates :: NonEmpty EstimateVersion        -- 見積りの履歴。先頭が最新（FR-AST-011）
  , disposal :: Maybe Disposal }

data EstimateVersion = EstimateVersion
  { effectiveFrom :: Day, conditions :: DepreciationConditions
  , decision :: Id 'KDecision }                  -- 根拠となる Estimate 判断（理由・前提を持つ）

data DepreciationConditions = DepreciationConditions   -- FR-AST-007
  { cost :: Money, depreciable :: Money, usefulLifeMonths :: Int, residual :: Money
  , method :: StraightLine, startOn :: Day, policy :: PolicyRef }
```

仕訳明細は任意で `resource :: Maybe (Id 'KResource)` を持ち、資産科目・累計額科目への明細と資源を結び付ける（6.8.1）。

### 6.15.2. 計算

```haskell
schedule :: RoundingMode -> AssetValuation -> [ScheduledCharge]   -- 償却予定。保存しない
data ScheduledCharge = ScheduledCharge { period :: PeriodId, amount :: Money, calc :: Calculation }
carryingAmount :: Id 'KResource -> AsOf -> BookState -> CarryingAmount   -- 取得・償却累計・その他の内訳
```

- 定額法：使用可能日の属する月から月割で計上する。各月の額は「（償却対象額 − 計上済み額）/ 残存月数」を方針の端数処理で丸め、最終月で丸め差を吸収する。各月の計算過程を `Calculation` として残す（FR-AST-008, FR-TRC-014）。
- 償却予定（`schedule` の結果）と確定償却（転記済み仕訳）を区別して表示する（FR-AST-009）。
- 帳簿価額の内訳は、資源に結び付いた確定明細から導出する（FR-AST-010）。

### 6.15.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| AS1 | 資産評価は、資源（または取得の経済的事実）を対象とする `CapitalizePPE` の確定判断を必要とする。取得原価はその判断の認識額と一致する。 | FR-AST-005 |
| AS2 | 償却は使用可能日の属する月より前に計上しない。使用可能日が未設定なら償却しない。 | FR-AST-006 |
| AS3 | 一つの資源・一つの期間の償却仕訳（下書きを含む）は高々一つ（転記キー `adj:dep:<資源>:<期間>`）。 | FR-AST-013, INV-008, AC-061 |
| AS4 | 償却累計額は償却対象額を超えない。 | FR-AST-008 |
| AS5 | 見積りの変更は Open な期間の日付から将来に向かって適用する。変更時点の帳簿価額を新しい基礎とし、過去の確定償却は変更しない（IAS 8 を参照）。 | FR-AST-011 |
| AS6 | 処分後は償却しない。処分日はその月までの償却を確定した後でなければならない。 | FR-AST-012 |

### 6.15.4. コマンド

| コマンド | 内容 |
| --- | --- |
| `RegisterResource` | 資源の登録（取得事実を関連付ける） |
| `EstablishValuation` | `CapitalizePPE` の確定判断と償却条件から資産評価を作成。条件は Estimate 判断として同じ Tx で記録 |
| `ReviseEstimate { conditions, effectiveFrom, reason }` | 新しい Estimate 判断（旧判断を Supersede）と見積り版の追加 |
| `RunDepreciation { period, post }` | 対象期間に予定のある全資産について、Measurement 判断（`Calculation` 付き、主体 = System）と償却仕訳（決算整理）を一つの Tx で作成する。仕訳は下書きとして生成し、確定は利用者の確認を経る（影響確認の後の対話確認、または `--post --yes`）。同じ転記キーの下書き・確定仕訳が既にある資産には何も作らない（REQ-CHG-001, AC-060, AC-061） |
| `DisposeAsset { fact, date, proceeds }` | 処分の経済的事実を対象とする判断と、取得原価・累計額の消去と売却損益の仕訳案を作成し、利用者の確認後に転記 |

### 6.15.5. 元帳との整合と制約

- 資産評価の帳簿価額の合計と、資産科目・累計額科目の元帳残高を突き合わせる（FR-AST-014, CHK-AST-02）。資源に結び付かない資産科目の明細は「資産台帳の管理対象外の金額」として明示する。
- 減損、再評価、構成部分別償却、定額法以外の償却方法は未対応として報告の `limitations` に表示し、未実施を理由に会計上問題がないとは扱わない（FR-AST-015）。
- 取得から処分までの経緯は、資源を起点とする会計グラフで確認できる（FR-AST-012）。

### 6.15.6. テスト観点

- 2027-01-10 取得・2027-02-01 使用可能・取得原価 1,000,000・耐用 60 か月・残存 0 の場合、2 月から月 16,666 円（切捨て）、最終月で丸め差を吸収し、合計が 1,000,000 になる（AS2, AS4）。
- 償却仕訳は下書きとして生成され、確認なしでは転記されない（AC-060）。
- 同じ期間の `RunDepreciation` の再実行で仕訳が増えない（AS3, AC-061）。
- 見積り変更後、過去の償却仕訳が不変で、以後の予定だけが変わる（AS5）。
- 処分後の償却が行われない（AS6）。


## 6.16. Tax（P2）

- 税務は独立したコンテキストとし、Fact・Decision・Ledger を読み取るのみで、Ledger に書き込まない（FR-TAX-001, FR-TAX-006）。
- 税務上の判断・評価・調整は税務コンテキスト自身の集約として記録し、国・地域と税制の適用期間を持つ（FR-TAX-003〜005）。
- 財務会計上の利益への加減算に限定しない独立計算を可能とするため、入力は経済的事実と税務判断とする（FR-TAX-007）。
- 初期リリースでは実装せず、報告の `limitations` とドキュメントで未対応範囲を明示する（FR-TAX-008）。
- 財務会計側の構造（事実と判断の分離、判断の `framework` 参照）が、税務を後から追加しても財務会計の記録構造を変えない拡張点である（NFR-MNT-004）。


# 7. 整合性検証

## 7.1. 検証の入力

```haskell
data CheckInputs = CheckInputs
  { load :: LoadReport                                -- 読込時の検証結果（9.4）
  , evidenceFiles :: Map (Id 'KEvidence) FileStatus   -- ハッシュ未照合は NotHashed
  , git :: Maybe GitFacts                             -- 未コミットの Tx、変更・削除された Tx、締めタグ。Git 不在なら Nothing
  , today :: Day }

checkBook   :: CheckInputs -> BookState -> [CheckResult]               -- owl check（21.3）
readiness   :: CheckInputs -> PeriodId -> BookState -> [CheckResult]   -- 締め準備（FR-CLS-001）
statusView  :: CheckInputs -> BookState -> StatusView                  -- owl status
```

いずれも純粋関数であり、IO で得た事実は `CheckInputs` として渡す。IO で得られなかった事実（Git 不在、ハッシュ未照合）に依存する項目は `NotChecked` とする。

## 7.2. 検証カタログ

区分は DEC-014 の 6 値に従う。**Error** は締めを阻害する不整合、**Warning** は理由付きの承認があれば締められる事項、**Info** は表示のみ、**Not Checked** は検証を実行していない項目（締めには理由付きの承認が必要）である。該当がなければ **Passed**、検証対象が存在しなければ **Not Applicable** となる。

| CHK | 内容 | 該当時の区分 | 不変条件・要件 |
| --- | --- | --- | --- |
| CHK-INT-01 | 貸借不一致の確定仕訳 | Error | INV-001, J1 |
| CHK-INT-02 | 存在しない・無効化済み（転記時点で）・集計科目への確定明細 | Error | INV-002, J4, A3 |
| CHK-INT-03 | 存在しない情報への参照 | Error | INV-003, FR-TRC-006 |
| CHK-INT-04 | コミット済みの Tx ファイルが作業ツリー上で変更・削除されている（`owl redact` が宣言した変更を除く）。Git 不在時は Not Checked | Error | INV-004, INV-013, FR-VER-006 |
| CHK-INT-05 | 締め済み期間に会計日を持つ、締め後に記録された確定仕訳・消込 | Error | INV-005 |
| CHK-INT-06 | 過剰消込（発生側・解消側） | Error | INV-006, C2 |
| CHK-INT-07 | 二重取消、取消関係の不整合 | Error | INV-007, J8 |
| CHK-INT-08 | 転記キーの重複 | Error | INV-008, J7, AS3 |
| CHK-INT-09 | 補助元帳（未消込明細）と元帳の不一致 | Error | FR-OPN-008 |
| CHK-INT-10 | 他の帳簿 ID の混入 | Error | INV-016 |
| CHK-INT-11 | 機能通貨以外の金額 | Error | INV-017 |
| CHK-INT-12 | Tx の分岐（同じ親を持つ Tx。Git による統合後の未確定状態） | Error | INV-015, FR-DST-007 |
| CHK-INT-13 | 未完了の書込の残骸（一時ファイル）、どの Tx からも参照されない証憑ファイル | Info | INV-014 |
| CHK-INT-14 | 循環・自己参照を禁止する関係の循環 | Error | FR-TRC-007 |
| CHK-INT-15 | 試算表の借方合計 ≠ 貸方合計、貸借対照表の等式不成立 | Error | INV-012, NFR-ACC-005 |
| CHK-EVD-01 | 証憑ファイルのハッシュ不一致 | Error | INV-011, FR-EVD-003 |
| CHK-EVD-02 | 証憑ファイルの紛失 | Warning | FR-EVD-008 |
| CHK-EVD-03 | 証憑要求の対象で証憑・宣言がない | Warning | FR-EVD-007 |
| CHK-EVD-04 | ハッシュ未照合の証憑 | Not Checked | AC-048 |
| CHK-OBS-01 | 未解決の観測情報 | Warning | FR-MAT-006, FR-CLS-002 |
| CHK-OBS-02 | 確認待ちの重複候補 | Warning | FR-MAT-003 |
| CHK-EVT-01 | 下書きの経済的事実 | Warning | FR-CLS-002 |
| CHK-DEC-01 | 判断のない確定事実、提案のまま未確定の判断 | Warning | FR-CLS-002 |
| CHK-DEC-02 | 要再判断（事実の改訂・取消、判断の改訂が仕訳に未反映） | Warning | FR-EVT-008, FR-DEC-010 |
| CHK-JNL-01 | 期間内の下書き仕訳（未転記） | Error | FR-CLS-002 |
| CHK-REC-01 | 照合対象科目で、期間を対象とする確定照合がない | Not Checked | FR-REC-010 |
| CHK-REC-02 | 説明されない照合差異、未照合明細 | Warning | FR-REC-004, FR-REC-005 |
| CHK-REC-03 | 陳腐化した照合 | Warning | FR-REC-008 |
| CHK-REC-04 | 外部明細の対象期間の欠落 | Warning | FR-REC-010 |
| CHK-AST-01 | 期間の償却予定に対応する確定償却がない（未実行の必須決算処理） | Warning | FR-CLS-002, FR-AST-009 |
| CHK-AST-02 | 資産台帳の帳簿価額と元帳残高の不一致 | Error | FR-AST-014 |
| CHK-AST-03 | 資産科目上の、資源に結び付かない金額 | Info | FR-AST-014 |
| CHK-COR-01 | 締め済み期間に影響する訂正（前期間の訂正）の存在 | Info | FR-COR-008, FR-COR-009 |
| CHK-POL-01 | 手動判断（方針外の処理）の存在 | Info | FR-POL-006 |
| CHK-OPN-01 | 正常な未決済債権債務、期日超過 | Info | FR-CLS-004, FR-OPN-005 |
| CHK-HIS-01 | 未コミットの Tx（Git に保存されていない変更） | Info | FR-VER-004 |
| CHK-HIS-02 | 締め記録に対応する締めタグがない | Warning | FR-VER-003 |

## 7.3. 状態表示との関係

`owl status` は上記のうち高速に評価できる項目（証憑ハッシュ照合を除く）を評価し、要件定義書 17.3 の分類（Observations / Accounting / Evidence / Open items / Reconciliation / Integrity）に History（未コミット件数）を加えて集約表示する。各項目の状態語（`PASSED` / `INFO` / `WARNING` / `ERROR` / `NOT CHECKED` / `N/A`）を必ず表示し、次の行動（UX-005）を項目ごとに示す。


# 8. 集約とトランザクション境界

| 集約 | 自ら保証する不変条件 | 他集約の状態を読んで decide で確認する不変条件 |
| --- | --- | --- |
| Book | B2, B3 | — |
| Account | A1〜A4 | A5（Ledger）, A6（Ledger, Clearing）, A7（Clearing） |
| FiscalYear | PR1 | — |
| Evidence / EvidenceLink / Waiver | E1〜E3 | 対象の存在 |
| ImportProfile / ImportBatch / Observation | I1, I3, I4 | I2（Fact） |
| BusinessEvent / FactLink | F1, F2, F4, F6 | F5（Decision） |
| AccountingPolicy | PO1, PO3, PO4 | PO2（Closing） |
| AccountingDecision | D1, D2, D7, D8 | D3（Account）, D4/D5（Policy）, D6（Fact） |
| JournalEntry | J1, J2, J6, J9, J12 | J3（Book）, J4（Account）, J5（Period/Closing）, J7/J8（Ledger 全体）, J10（Clearing）, J11 |
| Clearing | C5, C6 | C1, C3（Ledger）, C2（Clearing 全体）, C4（Closing） |
| Reconciliation | R2, R3 | R1（Reconciliation 全体） |
| PeriodClose | CL1, CL3 | 締め準備（全コンテキスト）, CL2 |
| FinalizedReport | 一意性 | — |
| EconomicResource / AssetValuation | AS2, AS4, AS6 | AS1（Decision）, AS3（Ledger）, AS5（Closing） |

**トランザクション境界の決定**：

- 一つのコマンドが一つの Tx（一つのファイル）を生成し、その中に複数集約のイベントを含めてよい（例：判断の確定と仕訳の下書き、取消と消込の取消、締めと報告の確定）。
- 複数集約にまたがる不変条件（J5, C2 等）は、帳簿全体の状態を入力とする decide で検証する。
- 帳簿単位の排他ロックにより同時更新を禁止する（NFR-REL-004 が認める方式）。これにより、集約をまたぐ検証と書込の間に他の更新が割り込まない。
- 個人・小規模の単一利用者・ローカル実行という前提では、集約ごとの楽観ロックや結果整合性は不要と判断する。分散時の整合は 9.8 の分岐検出で扱う。


# 9. 永続化

## 9.1. 帳簿ディレクトリ

```
<book>/                              # 帳簿 = このディレクトリ = Git リポジトリ（DEC-007, NFR-LOC-003, AC-049）
  owl.toml                           # 帳簿の識別（TOML, DEC-004）。Git 管理対象
  profiles/<name>.toml               # 取込プロファイル（DEC-009）。Git 管理対象
  tx/2027/02/00000042-<uuid>.json    # Tx。記録月（UTC）ごとのディレクトリ。追記のみ
  evidence/sha256/ab/<hash>.<ext>    # 証憑と取込元 CSV
  .owl/                              # 端末ローカル領域。Git 管理外・バックアップ対象外
    config.toml                      # 端末ごとの設定（利用者名、表示言語）
    lock/  tmp/  cache/
  .gitignore                         # ".owl/" を記載
```

```toml
# owl.toml
[book]
format = 1
id = "0193f1c2-7a4e-7c11-9d2a-3f9a2c7171e0"

# .owl/config.toml
[user]
name = "owner"      # 未設定なら OWL_USER → OS のユーザー名
[ui]
language = "ja"     # "en" | "ja"（既定 "en"）。OWL_LANG で上書き
```

- TOML には会計上の意味を持つ情報を置かない（DEC-004）。会計方針・勘定科目・帳簿設定のうち会計処理に影響するものは、イベントとして Tx に記録する。
- `owl.toml` の `book.id` と `BookCreated` イベントの帳簿 ID は一致しなければならない（INV-016）。
- `owl` は現在のディレクトリから上位へ `owl.toml` を探して帳簿を決定する。`--book <dir>` または環境変数 `OWL_BOOK` で明示できる。複数の帳簿は別々のディレクトリ（別々のリポジトリ）であり、互いを参照しない（FR-BOOK-002）。

## 9.2. Tx ファイル

```json
{
  "format": 1,
  "book": "0193f1c2-7a4e-7c11-9d2a-3f9a2c7171e0",
  "tx": "0195a3e8-1b2c-7d40-8e6f-9a1bf03d9a1c",
  "seq": 42,
  "parent": "0195a3e7-ff10-7a21-b3c4-5d6e7f8a9b0c",
  "recordedAt": "2027-02-28T01:15:00Z",
  "actor": { "user": "owner" },
  "command": { "name": "clear", "summary": "CLR-6d0e5b38 600,000 JPY" },
  "events": [
    { "type": "ClearingRecorded", "v": 1,
      "clearing": "0195a3e8-1b2c-7d41-a0b1-c2d36d0e5b38",
      "account": "0193f1c2-7a50-7e02-8f13-2a3b0d4e91aa",
      "appliedOn": "2027-02-28",
      "allocations": [ { "origination": "…3f9a2c71/2", "resolution": "…9b1d44e0/1",
                         "amount": { "currency": "JPY", "minor": 600000 } } ] }
  ]
}
```

- `seq` と `parent` は会計イベントの適用順序（因果順序）を表すドメイン上の情報であり、再生の決定性のために必要である。保存の履歴（Git のコミット）とは別物である。
- Tx の内容の改変検出は Git に委ね、OWL は独自のハッシュ連鎖を持たない（29.1）。
- イベントは型名と版（`v`）を持つ。取込イベントは、使用したプロファイルの内容の写しとそのハッシュを含む（DEC-004, FR-IMP-003）。
- JSON は整形して書き、キー順序を固定する（決定性、DR-041）。金額は整数、日付は `YYYY-MM-DD`、日時は UTC の ISO 8601 で書く。

## 9.3. 書込手順

```
1. .owl/lock/ を createDirectory で作成（既存なら失敗 → E-STO-001 Locked、保持者の情報を表示）
2. 読込時の最終 Tx と現在の最終 Tx が同じことを確認（不一致なら再読込して decide をやり直す）
3. 証憑ファイルがあれば evidence/ へ一時名でコピー → fsync → 名前変更（Tx より先）
4. Tx を .owl/tmp/<uuid>.json に書く → fsync
5. tx/<年>/<月>/<seq>-<uuid>.json へ名前変更（同一ボリューム内の原子的置換）
6. ロック解除（bracket で必ず実行）
```

- 中断が 4 以前で起きた場合、Tx は存在せず、帳簿は変更前の状態のまま（NFR-REL-001, NFR-REL-002, AC-054）。3 でコピー済みの証憑ファイルは「どの Tx からも参照されない証憑」として `CHK-INT-13`（Info）に表示され、次回同じ証憑を登録すると再利用される。自動削除はしない。
- 保存容量不足等の書込失敗は Tx を作らずに `InfrastructureError` とする（3.5, 23.5）。
- ロックの残留（異常終了）は、保持者のプロセス ID と取得日時を表示し、`owl unlock --force` で利用者が明示的に解除する。
- Git へのコミットは Tx の追記とは別の操作である（9.7）。

## 9.4. 読込と検証

```haskell
loadBook :: FilePath -> ExceptT AppError IO (LoadReport, [Tx])
data LoadReport = LoadReport
  { seqGaps :: [Gap]                -- 親 Tx が存在しない Tx
  , forks :: [Fork]                 -- 同じ親を持つ複数の Tx（9.8）
  , foreignTx :: [FilePath]         -- 他の帳簿 ID
  , leftovers :: [FilePath] }       -- 一時ファイルの残骸
```

| 状況 | 扱い | 要件 |
| --- | --- | --- |
| 未対応の形式版・イベント版（新しすぎる） | 読込を拒否し、OWL の更新を案内する | DR-043 |
| 復号できない Tx | 読込を拒否し、ファイルと位置を示す | 23.5 外部ファイル破損 |
| 親の欠落・他帳簿の Tx | 照会は可能（警告付き）、更新は拒否。`owl check` で詳細を表示 | FR-VER-006, AC-056 |
| コミット済み Tx の変更・削除（Git で検出） | 同上。CHK-INT-04 | FR-VER-006, AC-056 |
| 分岐 | 9.8 | FR-DST-007 |

外部ツール（エディタ、Git）で直接変更された帳簿も、読込後に必ず第7章の検証の対象とし、検証なしに正常な会計記録として扱わない（FR-VER-006）。

改変の検出は Git の作業ツリーとコミットの比較に依存する。適切な権限を持つ者が Git の履歴そのものを書き換えた場合は検出できない。OWL は改ざん不可能な記録を提供するとは主張せず、この限界をドキュメントと `owl check` の出力に明記する（NFR-SEC-009）。

## 9.5. 証憑ストア

- 登録時に内容をハッシュし、`evidence/sha256/<先頭2文字>/<ハッシュ><拡張子>` にコピーする（DEC-005）。元ファイルは変更しない。
- 帳簿外のファイルを参照し続ける方式は採らない。帳簿ディレクトリ（リポジトリ）だけで複製・バックアップが完結する（NFR-BKP-002, FR-DST-003）。
- 証憑は Tx と同様に Git で管理する。大きな証憑には Git LFS 等を利用者が選べるが、その場合はバックアップ（9.9）に含まれないことを警告する。

## 9.6. 形式の版管理

- 帳簿の形式版（`owl.toml` の `book.format`）、Tx の形式版（`format`）、イベントの版（`v`）を分けて持つ。
- イベント定義を変更する場合は新しい版を追加し、復号時に旧版を最新版へ変換する関数（アップキャスタ）を通す。既存ファイルは書き換えない（DR-042：追記型の帳簿を壊さない移行方法）。
- 形式仕様は `docs/data-format.md` として公開する（DR-041）。

## 9.7. Git による履歴管理（DEC-007）

前提：Git 2.30 以上が PATH 上にあること。OWL は `process` で `git` コマンドを呼び出し、Git のライブラリにはリンクしない。

| OWL の操作 | Git の操作 | 要件 |
| --- | --- | --- |
| `owl init` | 既存リポジトリの外なら `git init`。`.gitignore` を作成し、初回コミット | FR-VER-001 |
| `owl commit [-m]` | `git add -- owl.toml profiles tx evidence` の後、同じパスに限定して `git commit`。メッセージは意味的差分の要約（6.14.4）＋利用者のメッセージ | FR-VER-001 |
| `owl close` | 締め Tx の追記後、コミットと注釈付きタグ `close/<期間>` | FR-VER-003, FR-CLS-013 |
| `owl tag` | `git tag -a` | FR-VER-001 |
| `owl status` の History 欄 | `git status --porcelain`（未コミットの Tx 数、変更・削除されたコミット済み Tx） | FR-VER-004, FR-VER-006 |
| `--at <ref>`、`owl diff` | `git rev-parse`、`git ls-tree`、`git cat-file --batch` | FR-HIS-003, FR-VER-002 |
| `owl backup` / `owl restore` | `git bundle create --all` / `git clone` | NFR-BKP-* |
| `owl merge`（P1） | `git merge --no-commit --no-ff` / `git merge --abort` | FR-DST-004 |

- **Git がない場合**：記帳・照会・検証・報告は動作する（NFR-LOC-001）。履歴操作（commit・tag・Git 参照の `--at`・Git 参照の diff・backup）は `E-GIT-001 GitNotFound` とする。Git に依存する検証項目は Not Checked と表示する。
- **会計上の確定とコミットの区別**：転記・締め等の会計上の確定はイベントとして Tx に記録した時点で成立する。コミットはその保存であり、コミットしないことは会計上の未確定を意味しない（29.2）。
- **締めとタグ**：締め Tx の追記に成功し、コミットまたはタグ付けに失敗した場合も、締めは有効である。`CHK-HIS-02`（締めタグなし）で警告し、同じ `owl close <期間>` を再実行するとコミットとタグ付けだけを行う。
- OWL は自分のパス（`owl.toml`, `profiles/`, `tx/`, `evidence/`）以外をステージ・コミットしない。他のブランチや無関係なファイルに触れない。
- Git の `user.name` / `user.email` 未設定などの Git 側のエラーは `InfrastructureError` として、Git の出力と解決方法を表示する。

## 9.8. 分散運用（DEC-008）

- 帳簿の複製は `git clone` で、変更の受け渡しは利用者が選んだ任意の Git リモート（USB ストレージ上のベアリポジトリ等を含む）で行う。中央サーバーを必要としない（FR-DST-001〜003）。
- 二つの複製で独立に追加された Tx はファイル名が一意であるため、Git の統合で文字列の競合にならない（FR-DST-006）。統合後は同じ親を持つ Tx（分岐）が生じる。

初期リリース：

1. 読込時に分岐を検出する（CHK-INT-12, INV-015）。
2. 照会のため、分岐した各系列を決定論的な順序（親子関係による位相順。同順位は Tx の UUID 順）で並べて再生し、第7章の全検証を実行する。重複計上・過剰消込・重複取消・重複償却・締め済み期間への転記・参照切れ等、検証で検出できる意味的競合を、対象の Tx・系列・主体とともに表示する（FR-DST-005, FR-DST-008）。並べた順序は表示のためだけのものであり、確定しない。
3. 分岐を解消するまで更新コマンドを `E-STO-004 Diverged` で拒否する（FR-DST-007）。
4. 利用者は Git の操作（`git merge --abort`、統合前のコミットへの復帰等）で統合を取り消せる。OWL は Tx ファイルを書き換えないため、統合前の状態は Git に残る（FR-DST-009）。
5. `owl merge` は未対応である旨を表示し、外部ツールで統合された状態を OWL が整合性を保証した統合として扱わない（FR-DST-010）。

P1（`owl merge`）：`git merge --no-commit --no-ff` → 2. の検証 → 競合がなければ、両系列の最終 Tx を親に持ち、確定した適用順序を明示した統合 Tx を追記してコミットする。競合があれば `git merge --abort` で統合前に戻す。Tx の記録日時は順序の根拠にしない（DR-013）。

## 9.9. バックアップと復元

| 操作 | 内容 | 要件 |
| --- | --- | --- |
| `owl backup <dest>` | 未コミットの Tx があれば拒否し、先に `owl commit` を案内する。`git bundle create <dest>/<帳簿名>-<日時>.bundle --all` と `git bundle verify` を行う。別ファイル `<…>.owl.json` に、最終コミット、Tx 件数、試算表ダイジェスト、確定報告ダイジェストを記録する。 | NFR-BKP-001, AC-050 |
| 範囲の明示 | バンドルは全コミット・全タグ・コミット済みの証憑を含む。`.owl/`（ロック・キャッシュ・端末設定）は含まない。Git LFS 管理の証憑は含まれないため警告する。 | NFR-BKP-002 |
| `owl restore <bundle> <dir>` | 復元先が存在しないか空のディレクトリでなければ拒否する。`git clone` の後、全検証（証憑ハッシュ照合を含む）と、試算表・確定報告のダイジェスト比較の結果を表示する。 | NFR-BKP-003〜005, AC-051, AC-052 |

帳簿ディレクトリは自己完結しているため、ディレクトリのコピーも有効な複製・バックアップの手段である（FR-DST-002）。バックアップ形式を独自に定義しない（29.1）。

## 9.10. 状態キャッシュ（DEC-019）

- `.owl/cache/state.bin` に、再生済みの `BookState` を `binary` 形式で保存する。キーは「キャッシュ形式版、OWL の版、各月ディレクトリの Tx 名一覧のハッシュ、最終 Tx」とする。
- 起動時は各月ディレクトリの Tx 名一覧を比較する。変化のない月はキャッシュを使い、新しい Tx だけを追加で再生する。過去の月に追加・削除があれば、キャッシュを破棄して全件を再生する。
- 名前を変えない内容の改変はキャッシュでは検出しない。内容の改変は Git（CHK-INT-04）で検出し、`owl check` は常に全件を再生してキャッシュの結果と比較する。
- `--at` による過去状態の再生はキャッシュを使わない。
- キャッシュは導出物であり、削除しても全件の再生で再構築される。正本にしない（29.1）。検索用インデックスは導入しない。必要になった場合は同じ規則で `.owl/cache/` に置く。

## 9.11. 例外的な削除（DEC-022）

確定記録を変更できる操作は `owl redact` だけである。

| 項目 | 内容 |
| --- | --- |
| 対象 | 証憑ファイルの実体、観測情報の原文セル、摘要・取引先名・メモ等の自由記述文字列 |
| 対象外 | 金額、日付、勘定科目、識別子、関係、状態（会計上の不変条件と追跡可能性を壊すため） |
| 手順 | 1. 対象と理由を指定し、影響（書き換える Tx ファイル、表示が変わる情報）を表示して確認を得る（`--yes`）。2. 該当 Tx ファイルの対象値を `{"redacted": "<元の値の SHA-256>"}` に置き換え、証憑ファイルを削除する。3. `Redacted { targets, reason }` イベントを新しい Tx として追記する。4. コミットする。 |
| 表示 | 抹消した値は `REDACTED`、証憑は `Redacted`（紛失と区別）と表示する |
| 検証 | CHK-INT-04 は `Redacted` イベントが宣言した変更を除外して判定する |
| 限界 | 過去のコミットには元の値が残る。完全な除去には Git の履歴書換えツール（`git filter-repo` 等）が必要であり、その手順を `docs/redaction.md` に記載する。OWL は Git 履歴を書き換えない（29.1） |


# 10. アプリケーション層

## 10.1. ユースケース

| ユースケース | CLI | 処理 | 要件 |
| --- | --- | --- | --- |
| 帳簿の作成 | `owl init` | `CreateBook` | UC-001, FR-BOOK-001, UX-003 |
| 期首残高 | `owl opening` | 期首残高仕訳の作成・転記、証憑関連付け | FR-BOOK-004 |
| 銀行明細の取込 | `owl import` | 証憑登録 ＋ `ImportStatement`（一つの Tx） | UC-002, FR-IMP-* |
| 同一性の確認 | `owl match` | 候補照会、`IdentifyObservation` 等 | FR-MAT-* |
| 事実の記録 | `owl add` | `RecordFact` | FR-EVT-* |
| 会計判断 | `owl decide` / `owl review` | `RecordDecision` / `ConfirmDecision` | FR-DEC-* |
| 転記 | `owl post` | `Post` | FR-JNL-* |
| 単純な取引の一括操作 | `owl add … --entry … --post` | `RecordFact` ＋ `RecordDecision` ＋ `Post` を一つの Tx で。3 つの記録は別々に残る | 7.1, UX-018 |
| 機材の購入と未払金 | 証憑登録 → `owl add purchase` → `owl decide` → `owl post` | 上記の組合せ | UC-003 |
| 部分決済・全額決済 | 取込 → `owl match` → `owl decide`（Settlement）→ `owl post` → `owl clear` | | UC-004, UC-005 |
| 一括決済 | `owl clear <支払明細> --to A=… --to B=… --to C=…` | `Clear` | UC-006 |
| 消込の訂正 | `owl amend CLR-…` | `CorrectClearing` | UC-007 |
| 会計判断の訂正 | `owl amend DEC-…` | `SupersedeDecision` ＋ `Correct`（同一 Tx、影響確認必須） | UC-008 |
| 財務諸表から証憑まで | `owl report bs` → `owl explain`/`owl trace`/`owl graph` | 照会 | UC-009 |
| 銀行残高照合 | `owl reconcile` | Reconciliation 一式 | UC-010 |
| 月次締め | `owl status` → `owl close 2027-01 --dry-run` → `owl close 2027-01 --ack …` | `ClosePeriod` | UC-011 |
| 過去の財務情報の比較 | `owl diff close/2027-01 HEAD --period 2027-01` | 照会 | UC-012 |
| 過去時点の帳簿 | `owl report bs --as-of … --at close/…` | 照会 | UC-013 |
| 固定資産 | `owl asset register / establish / depreciate / revise / dispose` | 6.15.4 | DEC-013, FR-AST-* |
| 帳簿状態の保存 | `owl commit` / `owl tag` | 9.7 | FR-VER-001 |
| バックアップ・復元 | `owl backup` / `owl restore`（git bundle） | 9.9 | UC-014 |
| 分散変更の競合 | `git pull` 等の後、読込時に検出 | 9.8 | UC-015 |
| 例外的な削除 | `owl redact` | 9.11 | DEC-022 |

## 10.2. 影響確認（プレビュー）

重要な変更（訂正・取消・改訂・消込の取消・締め・期間再開・関連付けの訂正）は、実行前に影響を表示する（UX-010）。

```haskell
impact :: Context -> Command -> BookState -> Either DomainError Impact
impact ctx cmd s = do
  accepted <- decide ctx cmd s
  let s' = foldl' (apply provisionalHeader) s (events accepted)
  pure Impact { diff = semanticDiff WholeBook (s, current) (s', provisional)
              , affected = affectedEntities s s'      -- 債権債務・消込・照合・資産・判断・報告・締め済み期間
              , notices = notices accepted }
```

影響確認は意味的差分（6.14.4）の再利用であり、専用の影響計算ロジックを持たない。表示項目は FR-COR-007, FR-COR-008, FR-EVT-008, FR-DEC-010, FR-MAT-005 の列挙に対応する：残高の増減、財務要素の増減、影響を受ける未消込明細・消込・照合（陳腐化）・資源・判断（要再判断）・確定報告・締め済み期間。

- 端末が対話可能で `--yes` がない場合：影響を表示して確認を求める。
- 端末が対話不能で `--yes` がない場合：影響を表示して `E-CLI-002 ConfirmationRequired` で終了する（UX-011）。
- `--dry-run`：影響を表示して何も書かずに終了する。

## 10.3. 実行文脈の生成

| 項目 | 取得元 |
| --- | --- |
| `ctxNow` | システム時計（UTC） |
| `ctxActor` | `OWL_USER` → `.owl/config.toml` の `user.name` → OS のユーザー名 |
| `ctxIds` | UUIDv7 の無限列（時計＋`entropy`） |

テストでは固定時刻・固定主体・固定識別子列を与え、結果を完全に再現可能にする。

## 10.4. エクスポート

| 出力 | 形式 | 内容 | 要件 |
| --- | --- | --- | --- |
| `owl export journal` | CSV, JSON | 仕訳 ID、明細番号、会計日、科目コード・名、借方/貸方、金額、通貨、摘要、取引先、由来の識別子（判断・事実・証憑） | FR-EXP-002 |
| `owl export report` | CSV, JSON, テキスト | 確定報告または指定の報告。ヘッダ（範囲・状態・方針・制約）を含む | FR-EXP-003 |
| `owl export trace` | JSON | ノード（識別子・種別・要約）と関係（6.13.1 の Edge）の一覧 | FR-EXP-004 |
| `owl export all` | JSON | 帳簿全体の現在状態 ＋ 関係 | FR-EXP-001 |

- 範囲は `--period` / `--from` / `--to` / `--at` で指定する（FR-EXP-005）。
- CSV 等で出力できない情報（判断の根拠、関係）がある場合、出力の先頭コメントと標準エラーにその旨を示す（FR-EXP-006）。
- 出力物には「OWL 帳簿の写しであり正本ではない」ことを記載する（FR-INT-003）。
- 出力物に証憑の内容や履歴が含まれる場合は、実行時に明示する（NFR-SEC-006）。
- hledger 形式（FR-INT-001）は P1 の優先対象、Beancount はその後とする（DEC-018）。外部形式からの再取込（FR-INT-004）は P2 とし、その際は失われた由来情報を「不明」として扱い、推測で補わない。


# 11. CLI

## 11.1. 原則

- 形式：`owl <名詞|動詞> [下位コマンド] [引数] [オプション]`。オプション名は全コマンドで同じ意味に統一する（`--date`, `--reason`, `--as-of`, `--at`, `--period`, `--json`, `--yes`, `--dry-run`）（UX-001）。
- すべてのコマンドに `--help` と使用例を付ける。`owl help <topic>` で概念（観測情報・事実・判断・仕訳の違い等）を説明する（UX-002）。
- 出力は「概要 → 詳細」の段階表示とし、詳細は `--verbose` または識別子を指定した `owl show` で得る（UX-006）。
- 状態は必ず語で示し、色は補助とする（`PASSED`/`INFO`/`WARNING`/`ERROR`/`NOT CHECKED`/`N/A`）。`NO_COLOR` 環境変数、`--no-color`、非端末出力では色を使わない（UX-009）。
- `--json` は機械可読な安定した出力を返す（UX-011）。
- 対話と非対話（DEC-003）：必須項目が不足し、端末が対話可能で `--no-input` がない場合は質問で補う（`owl add` 等）。非対話時は不足項目を列挙して `E-CLI-001` とする。確認（10.2）も同じ規則に従う。
- 表示言語は英語と日本語（DEC-020）。`--lang`、`OWL_LANG`、`.owl/config.toml` の `ui.language` の順で決め、既定は英語とする。文言は `Owl.Cli.Messages` の言語別の表にだけ置き、`--json` の出力とエラーコードは言語によらず同一とする。
- 標準出力・標準エラーは UTF-8 に固定する（Windows コンソールを含む）。

## 11.2. コマンド体系

| コマンド | 下位コマンド・主な引数 | 主な要件 | 優先 |
| --- | --- | --- | --- |
| `owl init <dir>` | `--name --entity --fy-start --chart jp-sole-proprietor --policy owl-jp-ifrs-oriented` | FR-BOOK-001, UC-001 | P0 |
| `owl status` | `[--period]` | UX-004, UX-005, 17.3, FR-BOOK-005 | P0 |
| `owl account` | `add / list / show / tree / rename / move / deactivate / reactivate` | FR-ACC-* | P0 |
| `owl period` | `list / add-year / reopen <period> --reason` | FR-PRD-*, FR-CLS-017 | P0 |
| `owl policy` | `show / list / adopt --effective-from --reason` | FR-POL-* | P0 |
| `owl opening` | `--line <科目>:<dr|cr>:<金額>[:取引先[:期日]] … --evidence / --waive-evidence` | FR-BOOK-004 | P0 |
| `owl evidence` | `add <file> [--kind --link <ID>] / list / show / verify / link / unlink / supersede / withdraw / waive <ID> --not-required|--unobtainable --reason` | FR-EVD-* | P0 |
| `owl import` | `<csv> --profile <name> [--account --from --to] / profile add|list|show / list / show <IMP>` | FR-IMP-* | P0 |
| `owl match` | `[OBS]`（未解決一覧・候補）`/ confirm OBS EVT / reject / duplicate / ignore / unresolve` | FR-MAT-* | P0 |
| `owl add <kind>` | `--date --amount --counterparty --desc [--from OBS] [--evidence EVD] [--draft] [--entry … --post]` | FR-EVT-*, 7.1 | P0 |
| `owl event` | `show / edit / confirm / revise / retract / link` | FR-EVT-* | P0 |
| `owl decide <EVT…>` | `--entry <借方科目>=<貸方科目>[:金額] | --line … | --no-entry` `--treatment --reason --estimate --manual --propose --post` | FR-DEC-* | P0 |
| `owl review` | 未確定事項（下書き事実・提案判断・要再判断・不正な下書き仕訳）の一覧と確定 | FR-DEC-007, FR-DEC-008, 7.2 | P0 |
| `owl journal` | `new / edit / discard / show / list` | FR-JNL-007, FR-JNL-009 | P0 |
| `owl post` | `<JE…> | --all-valid [--period]` | FR-JNL-* | P0 |
| `owl reverse <JE>` | `--date --reason [--cascade]` | FR-COR-001, FR-COR-006 | P0 |
| `owl amend <ID>` | 種別で振り分け：JE→訂正仕訳、EVT→改訂、DEC→判断の改訂（＋仕訳訂正）、CLR→消込の訂正、OBS→関連付けの訂正 | FR-COR-*, FR-EVT-007, FR-DEC-009, FR-CLR-010 | P0 |
| `owl items` | `[--account --counterparty --overdue --as-of --at --all]` | FR-OPN-* | P0 |
| `owl asset` | `register / establish / list / show / schedule / depreciate --period / revise / dispose` | FR-AST-*, DEC-013 | P0 |
| `owl clear` | `<解消明細> --to <発生明細>=<金額> … [--date] / cancel <CLR> --reason / candidates <明細>`（候補は P1） | FR-CLR-* | P0 |
| `owl reconcile` | `start <科目> --until <日> [--balance] / pair / unpair / justify / confirm / show` | FR-REC-* | P0 |
| `owl show <ID>` | 任意の識別子の詳細 | UX-014 | P0 |
| `owl find` | `--date --amount --account --counterparty --text --kind` | UX-013 | P0 |
| `owl log [ID]` | Tx 履歴 | FR-HIS-001, FR-HIS-002 | P0 |
| `owl trace <ID>` | `[--up|--down]` 由来と訂正の連鎖を直線的に表示 | FR-TRC-011, 17.7 | P0 |
| `owl graph <ID>` | `--depth --relations --kinds --period --as-of --at --limit` | FR-GRP-* | P0 |
| `owl explain` | `<ID> | balance <科目> [--as-of] | figure <報告> <行>` | FR-TRC-013, FR-TRC-014, 17.5 | P0 |
| `owl diff <A> [<B>]` | `[--period]`（B の既定は作業中の状態） | FR-DIF-*, 17.6 | P0 |
| `owl check` | `[--fast]`（証憑ハッシュ照合を省略し、その項目を NOT CHECKED と表示） | 21.3 | P0 |
| `owl close` | `<period> | --year <FY>` `[--dry-run] [--ack <CHK>=<理由> …]` | FR-CLS-* | P0 |
| `owl report` | `tb | bs | pl | journal | ledger <科目>` `[--period --as-of --at --include-drafts --compare --finalize]` `/ show <RPT> [--verify]` | FR-RPT-* | P0 |
| `owl export` | `journal | report | trace | all` `--format csv|json --out` | FR-EXP-* | P0 |
| `owl commit` | `[-m <メッセージ>]`（OWL のパスだけをコミット） | FR-VER-001, FR-VER-004 | P0 |
| `owl tag` | `<name> [REF] / list`（Git タグ） | FR-VER-001, FR-VER-003 | P0 |
| `owl backup <dest>` / `owl restore <bundle> <dir>` | git bundle | NFR-BKP-* | P0 |
| `owl redact <ID>` | `--field <名前> | --evidence-file` `--reason` | DEC-022 | P0 |
| `owl unlock --force` | 残留ロックの解除 | 9.3 | P0 |
| `owl merge` | 初期は未対応である旨を表示。P1 で Git 統合＋意味的検証＋確定/中止 | FR-DST-004, FR-DST-010 | P1 |

要件定義書 17.2 の候補はすべて同名で採用した。`commit` は Git へのコミット（9.7）、`review` は判断と未確定事項の確認、`merge` は Git 統合と意味的検証（P1）である。

## 11.3. 識別子の入力

- 識別子は完全な UUID、表示形式（`JE-3f9a2c71`）、または末尾 6 桁以上の一意な省略形で指定できる（5.2）。
- 勘定科目は科目コード、科目名、`AC-…` のいずれでも指定できる。曖昧な場合は候補を列挙してエラー。
- 仕訳明細は `JE-…/<n>` で指定する。
- 出力に表示した識別子は、そのまま他のコマンドの引数に使える（UX-014, UX-015）。

## 11.4. 出力

要件定義書 17.3〜17.7 の表示例を標準形とする。識別子の形式のみ本書 5.2 に従う。以下は会計グラフの例（17.4 に対応）。

```
$ owl graph JE-219e2d23/2

● EVD-f26e86ff  Invoice                       JPY 1,000,000
│
● EVT-94eaaa2a  Purchase: equipment            2027-01-10
│
● DEC-114e25e8  Recognized as PPE (CapitalizePPE)
│                 Policy: owl-jp-ifrs-oriented@1
│
● JE-219e2d23/2 Payable recognized  [未払金 Cr] JPY 1,000,000
│
├──● CLR-5978f719  Clearing 2027-02-28          JPY   600,000
│  ├── JE-114e25e8/1  Payment [未払金 Dr]
│  └── OBS-85762cb6   Bank 2027-02-28  -600,000
│
├──● CLR-2f668de9  Clearing 2027-03-31          JPY   400,000
│  ├── JE-0e9cc954/1  Payment [未払金 Dr]
│  └── OBS-6745a960   Bank 2027-03-31  -400,000
│
◆ FULLY CLEARED
  Original     JPY 1,000,000
  Cleared      JPY 1,000,000
  Outstanding  JPY         0
```

由来に欠落がある場合は、該当ノードに `? MISSING EVIDENCE` のように語で示す（FR-TRC-025）。

## 11.5. エラー表示

UX-012 の 4 項目（何が・どの情報が・なぜ・何をすべきか）を固定の構成で表示する。

```
error[E-JNL-001]: journal entry JE-219e2d23 is not balanced
  what : debit 1,000,000 JPY / credit 900,000 JPY (difference 100,000 JPY)
  why  : a posted journal entry must have equal debit and credit totals
  fix  : owl journal edit JE-219e2d23   (add or correct a line)
```

エラー出力には識別子と、原因の理解に必要な数値のみを含め、摘要・取引先・証憑の内容等は `--verbose` 指定時のみ表示する（NFR-SEC-007）。

## 11.6. 終了コード

| コード | 意味 |
| --- | --- |
| 0 | 成功（`check` / `status`：Error・Warning・Not Checked なし） |
| 1 | `DomainError`（不変条件違反等）、`check`：Error あり |
| 2 | 引数の誤り |
| 3 | `check`：Warning または Not Checked のみ（Error なし） |
| 4 | `InfrastructureError`（ロック、読込不能、形式未対応、書込失敗、Git の失敗） |
| 5 | 確認が必要（`--yes` なしの非対話実行） |
| 70 | 実行時例外（内部エラー。3.5） |


# 12. 非機能設計

## 12.1. 正確性・決定性

| 対策 | 要件 |
| --- | --- |
| 金額は整数、丸めは確定時に一度、丸め記録を残す（5.1） | DR-001, DR-004, NFR-ACC-001 |
| 確定仕訳は `post` 経由でのみ生成され、構成子は非公開 | INV-001, NFR-ACC-002 |
| 残高・未消込残高・報告は保存せず毎回導出 | NFR-ACC-005, DR-032 |
| decide/apply/照会は純粋関数。時計・乱数は Context で外から与える | NFR-ACC-006, 3.7 |
| 集計の順序は識別子・科目コード・会計日・Tx 連番で固定し、Map の走査順に依存する出力を作らない | INV-009 |
| 報告に計算仕様の版を記録 | FR-RPT-017 |

## 12.2. 信頼性

| 対策 | 要件 |
| --- | --- |
| 1 コマンド = 1 Tx の原子的追記（9.3） | NFR-REL-001, NFR-REL-002, INV-014 |
| 帳簿単位のロック | NFR-REL-004 |
| 冪等性：取込（ファイルハッシュ）、観測（指紋）、転記（転記キー）、締め（既締め）、確定報告（仕様＋基準 Tx）、証憑（ハッシュ） | NFR-REL-003, INV-008 |
| すべての失敗はエラーとして終了コードに反映し、部分成功を成功と表示しない | NFR-REL-005 |
| 長時間処理（取込、全検証、バックアップ）は 1 秒を超える場合に進捗を標準エラーへ表示（端末時のみ） | NFR-PRF-004 |

## 12.3. ローカルファースト・セキュリティ・プライバシー

| 対策 | 要件 |
| --- | --- |
| ネットワークを扱うライブラリに依存しない。依存一覧に通信ライブラリが含まれないことをテストで確認する | NFR-SEC-001, NFR-LOC-001, AC-055 |
| テレメトリを実装しない | NFR-SEC-002 |
| 書込はすべて帳簿ルート配下。書込先パスは正規化後に帳簿ルート配下であることを確認する | NFR-SEC-004 |
| 読込は帳簿内のファイルと、利用者がコマンド引数で明示したファイル（証憑・CSV）のみ | NFR-SEC-004 |
| 外部入力（CSV、JSON、TOML、引数）はすべて境界で検証し、識別子は UUID 形式で検証 | NFR-SEC-003 |
| 確定記録からの機密情報の除去は `owl redact` の手順だけで行う（9.11） | NFR-SEC-005, DEC-022 |
| git コマンドは引数配列で呼び出し、シェルを経由しない | NFR-SEC-004 |
| エラー出力は最小限（11.5） | NFR-SEC-007 |
| 暗号化は OS・保存先の機能と併用する（ドキュメントで案内）。OWL 独自の暗号化は行わない | NFR-SEC-008 |
| 改ざん検出の限界を明記（9.4） | NFR-SEC-009 |
| 帳簿の共有・出力時に、証憑・履歴（下書きを含む Tx 列）が含まれることを表示 | NFR-SEC-005, NFR-SEC-006 |

## 12.4. 性能

**方式**：Tx 列の再生と状態キャッシュ（9.10）。通常の起動では、前回以降に追加された Tx だけを読む。

**測定条件**（DEC-019）：

| 項目 | 規模 S（NFR-PRF-006） | 規模 L（DEC-019） |
| --- | --- | --- |
| 確定仕訳 | 10,000 件（明細 約 25,000） | 100,000 件（明細 約 250,000） |
| 期間 | 1 会計年度 | 10 会計年度（締め 120 回、年度締め 10 回） |
| その他 | 事実 3,000、判断 3,000、消込 2,000、証憑メタデータ 1,000、資源 20 | 事実 30,000、判断 30,000、消込 20,000、証憑メタデータ 10,000、資源 200 |
| CSV | 1,000 行（UTF-8 と CP932） | 同左 |

- データは合成データ生成器（`test/Bench`）で作成する。
- 環境：x86_64 4 コア 2.5GHz 以上、メモリ 8GB、SSD。Windows 11 と Ubuntu LTS。ビルドは `-O2`。
- 測定：プロセス起動から終了までの実時間。ウォームアップ 1 回の後、5 回の中央値。キャッシュ有効（warm）と、キャッシュなし（cold）を測る。

**目標**：

| 操作 | S（warm） | L（warm） | L（cold） |
| --- | --- | --- | --- |
| `owl status` | 3 秒 | 3 秒 | 60 秒（キャッシュ再構築。進捗表示） |
| `owl trace`（1 件） | 2 秒 | 2 秒 | — |
| `owl import`（1,000 行） | 10 秒 | 10 秒 | — |
| `owl report bs` / `pl` | 5 秒 | 5 秒 | — |
| `owl check`（証憑ハッシュ照合を除く全件再生） | 10 秒 | 120 秒 | 120 秒 |
| 最大メモリ使用量 | — | 1GB 以内 | 1GB 以内 |

- S の目標は NFR-PRF-006 の暫定目標を正式値とする。L の目標は本書で設定した設計目標であり、M8（14章）の測定で確認する。未達の場合は理由とともに見直す。
- `owl status` は証憑のハッシュ照合を行わない（ファイル存在のみ確認）。ハッシュ照合は `owl check` で行い、`status` では NOT CHECKED と表示する（NFR-PRF-005：検証を黙って省略しない）。
- 月ごとの Tx ディレクトリにより、一つのディレクトリのファイル数を数千件程度に抑える。

## 12.5. 保守性

| 対策 | 要件 |
| --- | --- |
| コンテキストごとのモジュール分割と依存方向（4.2） | NFR-MNT-001 |
| Domain 配下のモジュールが `Owl.Infrastructure`・`Owl.Application`・`Owl.Cli`・`System.IO`・`Control.Exception` 等を import しないこと、`Double`/`Float`・`error`・`undefined`・`throw`・部分関数を使用しないことをテストで静的に確認する（ソースの走査） | NFR-MNT-002, DR-001, 3.5 |
| 会計基準・方針は Policy のデータであり、処理区分の追加はドメインの一箇所（`Treatment` と対応する判断検証）に局所化 | NFR-MNT-003 |
| 税務を財務会計に混在させない（6.16） | NFR-MNT-004 |
| 不変条件のテスト（第13章） | NFR-MNT-005 |
| 依存ライブラリの限定（3.4） | NFR-MNT-006 |

## 12.6. 移植性・国際化

| 対策 | 要件 |
| --- | --- |
| Windows / Linux / macOS で CI を実行 | NFR-PRT-001, DEC-002 |
| パス操作は `filepath`、改行コードは読込時に LF/CRLF の両方を受け付け、書込は LF に固定 | NFR-PRT-002 |
| 日付・数値の解釈は明示的な形式で行い、OS の地域設定・表示言語を使わない。CSV の文字コードはプロファイルで明示する | NFR-PRT-003, NFR-I18-001 |
| 文字列は UTF-8（`Text`）。日本語・英語の科目名・取引先・摘要を扱う | NFR-I18-002 |
| 表示形式（桁区切り・日付書式）と表示文言（英日）は Interface 層のみ。言語を変えても計算結果・`--json` 出力が同一であることをテストで確認 | NFR-I18-001, NFR-I18-003, DEC-020 |

## 12.7. 公開ドキュメント

NFR-OSS-003 に対応して以下を作成する：`README.md`（導入・基本操作）、`docs/requirements.md`、`docs/basic-design.md`（本書）、`docs/data-format.md`（形式仕様）、`docs/accounting-scope.md`（対応・未対応の会計処理、IFRS 参照範囲と非準拠の明示、税務未対応）、`docs/backup.md`（データ保全方法、Git の利用方法）、`docs/redaction.md`（例外的な削除と Git 履歴からの除去）、`LICENSE`（Apache License 2.0、DEC-001）、`docs/known-issues.md`。会計計算はすべてドメイン層の純粋関数として公開ソースで確認できる（NFR-OSS-004）。


# 13. テスト設計

## 13.1. 方針

- **テスト駆動**：各集約・ドメインサービスは、不変条件とユースケースの期待をテストとして先に書き（Red）、最小の実装で通し（Green）、整理する（Refactor）。
- **重心**：ドメイン層の例示テストと性質テストが最も厚い。永続化・CLI のテストは少数の統合・受入テストとする。

```
          ▲ 少
  受入（CLI ゴールデン, AC-*, 25.7）
  永続化・障害（一時ディレクトリ）
  性質テスト（QuickCheck, P-*）
  ドメイン例示テスト（Given-When-Then）
          ▼ 多
```

## 13.2. ドメインテスト（Given-When-Then）

```haskell
-- test/Support/Scenario.hs
given   :: [DomainEvent] -> Scenario
when_   :: Scenario -> Command -> Result
thenEvents  :: Result -> [DomainEvent] -> Expectation
thenRejects :: Result -> ErrorCode -> Expectation

-- 例：FR-CLR-006 / C2
it "C2 FR-CLR-006 rejects allocation exceeding remaining amount" $
  given [bookCreated, payablePosted ap1 1_000_000, paymentPosted pay1 1_200_000]
    `when_` Clear { allocations = [alloc ap1 pay1 1_100_000], .. }
    `thenRejects` E_CLR_001
```

- テスト用の Context は固定時刻・固定主体・固定識別子列を使う。
- テストデータビルダー（`aPurchase`, `anAccount "2110"`, `postedEntry …`）を `test/Support` に置き、標準勘定科目を前提とする。
- イベントの期待値は完全一致で比較し、エラーはコードと詳細データで比較する（文言に依存しない）。

## 13.3. 性質テスト

| ID | 性質 | 生成器 | 要件 |
| --- | --- | --- | --- |
| P-01 | `post` が成功した仕訳は常に貸借一致する | 任意の明細列 | 23.3, INV-001 |
| P-02 | 任意の確定仕訳とその反対仕訳の、科目ごとの純増減はゼロ | 任意の確定仕訳 | 23.3, FR-COR-001 |
| P-03 | 任意の消込・取消・訂正の列の後、全明細で `0 ≤ remaining ≤ original`、かつ `remaining = original − Σ有効な充当` | 未消込明細と消込コマンド列 | 23.3, INV-006 |
| P-04 | 同じ取込・同じ判断からの転記・同じ締めを二回実行した状態は一回実行した状態と等しい | 任意のコマンド | 23.3, INV-008 |
| P-05 | 同じ Tx 列の再生結果は常に等しい。Tx ファイルの列挙順に依存しない | 任意の Tx 列と順列 | 23.3, INV-009 |
| P-06 | **モデルベース**：現状態から有効・無効を含む任意のコマンド列を生成し、受理されたコマンドの適用後、常に第7章の CHK-INT-* がすべて Passed | コマンド列生成器 | NFR-ACC-001, 21.2 |
| P-07 | 全イベントの JSON 符号化・復号の往復で等しい | 全イベント型 | DR-041 |
| P-08 | `openItem` 科目で補助元帳と元帳残高が一致 | P-06 と同じ | FR-OPN-008 |
| P-09 | 任意の状態で試算表の借方合計 = 貸方合計、資産 = 負債 + 資本（導出行を含む） | P-06 と同じ | INV-012 |
| P-10 | 報告 R を Tx T 時点で計算した結果は、T 以降に Tx を追加しても `--at T` で同一 | 状態と追加コマンド列 | FR-RPT-017, INV-013 |
| P-11 | 判断から生成された任意の確定仕訳から、由来方向に事実まで到達でき、事実から派生方向に同じ仕訳へ到達できる | P-06 と同じ | INV-010, FR-TRC-004 |
| P-12 | 金額演算は通貨不一致で必ず失敗し、未対応通貨は入力境界で必ず拒否される | 任意の通貨コード | INV-017, DR-003 |
| P-13 | `normalizeRow` は任意の文字列入力に対して例外を投げず、`Right` か行エラーを返す | 任意のセル列 | FR-IMP-007, NFR-SEC-003 |
| P-14 | 状態キャッシュから追加再生した状態は、全件再生した状態と等しい | 任意の Tx 列と分割点 | 9.10, DEC-019 |
| P-15 | 定額法の償却予定の合計は償却対象額に等しく、各月の額は非負 | 任意の取得原価・耐用月数・残存価額・使用可能日 | FR-AST-008, AS4 |
| P-16 | 判断規則の適用結果は規則の並び順や実行回数によらず同一 | 任意の規則集合と事実 | DEC-016, INV-009 |

P-06 は最重要テストとする。コマンド生成器は現状態の識別子から妥当な参照を選ぶ一方、一定割合で不正な参照・過大金額・締め済み期間の日付を混ぜ、拒否されるべきコマンドが拒否されることも同時に確認する。

## 13.4. 追跡可能性テスト（23.4）

UC-003〜006 の帳簿を固定データとして構築し、以下を `explore` / `provenance` の結果で確認する：報告行 → 仕訳（AC-021）、仕訳 → 判断（AC-022）、判断 → 事実（AC-023）、事実 → 証憑（AC-024）、証憑 → 報告行（AC-025）、発生明細 ↔ 決済明細（AC-015, AC-016）、訂正前 ↔ 訂正後（AC-033）、根拠不足の明示（AC-030）、多対多で同一ノードが `SeenAbove` になること（AC-029）。

## 13.5. 障害テスト（23.5）

| 状況 | テスト方法 | 期待 |
| --- | --- | --- |
| 書込中の異常終了 | 一時ファイルのみ残した帳簿を作る | 読込成功、状態は変更前、CHK-INT-13 で表示 |
| 外部ファイルの破損 | Tx JSON の一部を壊す | 読込拒否、ファイルと位置を表示 |
| 証憑ファイルの紛失・変更 | evidence 配下を削除・改変 | CHK-EVD-02 / CHK-EVD-01 |
| 不正な参照 | コミット済みの Tx を手編集し存在しない ID を参照 | CHK-INT-03、Git による変更検出 CHK-INT-04 |
| Git による巻き戻し | コミット済みの Tx を削除するコミットを作る | `owl diff` で記録の消失として表示（取消ではない） |
| Git 不在 | PATH から git を外す | 記帳・照会は成功、履歴操作は `E-GIT-001`、Git 依存の検証は Not Checked |
| 実行時例外 | テスト用に例外を投げるコマンドを注入 | 終了コード 70、帳簿不変、ロック解放 |
| 取込の中断 | 取込処理を途中で失敗させる | Tx なし、再実行で正常取込 |
| 同一処理の再実行 | 同一コマンドを二回 | P-04 |
| 複数プロセスの更新 | ロックディレクトリを先に作成 | `E-STO-001`、帳簿不変 |
| 保存容量不足 | 書込先を書込不可にして書込失敗を模擬 | Tx なし、終了コード 4 |
| 復元の失敗 | 破損したバンドル | `git bundle verify` で拒否、復元先は空のまま |
| 分岐 | 二つの複製で別々に記帳し `git merge` | CHK-INT-12、意味的競合の表示、更新拒否、照会は可能 |

## 13.6. 過去状態の再現テスト（23.6）

UC-013 の筋書き（1 月を締める → 3 月に新しい証憑 → 1 月の仕訳を当期で訂正）で、`--at close/2027-01` と作業中の状態の両方について、仕訳・残高・未消込残高・適用方針・当時の判断・確定報告の再現（ダイジェスト一致）を確認する（AC-035, AC-038, AC-047）。

## 13.7. 受入テスト

- `Owl.Cli.Run.runOwl :: [String] -> IO ExitCode` を一時ディレクトリの帳簿に対して直接呼び、標準出力を期待ファイルと比較する（ゴールデンテスト）。
- 要件定義書 25.7 の 14 手順を一つの筋書きテストとして実装し、MVP の主要受入条件とする。
- 主要な出力は英語・日本語の両方でゴールデンテストを持つ（DEC-020）。
- AC-001〜AC-065 は、上記の筋書きと個別テストのいずれかに対応付ける。対応表は `test/Acceptance/Coverage.md` に置く。

## 13.8. UX 評価

23.7 の 10 の問いと 26.3 の 6 つの問いについて、25.7 の筋書きで作った帳簿を用い、各問いに答えるために必要なコマンドと操作数を記録する（26.2）。操作数は版ごとに比較し、増加した場合は理由を記録する。自動テストではなくリリース前の手順として実施する。

## 13.9. 要件カバレッジの機械確認

- テストの説明文に要件 ID・不変条件 ID を含める（例：`"J1 FR-JNL-003 …"`）。
- 第15章の対応表に現れる P0 の要件 ID のうち、どのテスト説明文にも現れない ID を列挙するスクリプトを CI で実行する（一覧の差分を見るだけの簡単なもの）。


# 14. 実装順序

各段階はテストを先に書き、段階の終わりに P-06（その時点で存在するコマンドに限る）を通す。

| 段階 | 内容 | 完了条件 |
| --- | --- | --- |
| M0 | owl.cabal の再構成（library / executable / test-suite、依存の整理）、テストハーネス | 空のテストが CI 三環境で通る |
| M1 | 共有カーネル（金額・識別子・日付）、Ledger の仕訳と転記、残高照会 | J1〜J7, P-01, P-02 |
| M2 | Book・Account（階層）・Period、永続化（Tx・ロック・読込検証・TOML）、エラー処理の三分類、Git 連携の基本（init / commit / status）、`init` / `account` / `journal` / `post` / `status` / `check` / `commit` | AC-001〜AC-004, AC-031, AC-054, P-05, P-07 |
| M3 | Evidence、Fact、Policy、Decision、Traceability（graph / trace / explain / show / log） | AC-005, AC-008〜AC-010, AC-021〜AC-030 |
| M4 | Ingestion & Matching（プロファイル、CP932、指紋、候補） | AC-006, AC-007, P-13 |
| M5 | Clearing、取消・訂正・改訂、影響確認 | AC-011〜AC-020, AC-032〜AC-034, P-03 |
| M6 | Asset Subledger（定額法・処分・見積り変更）、Reconciliation、Closing（締めタグ）、Reporting（確定報告を含む） | AC-039〜AC-048, AC-057〜AC-065, P-09, P-10, P-15 |
| M7 | History（Git 参照の `--at` / diff / log）、backup / restore（git bundle）、redact、export、日本語表示 | AC-035〜AC-038, AC-049〜AC-053, AC-055, AC-056, 25.7 筋書き |
| M8 | 状態キャッシュ、性能測定（規模 S・L）、ドキュメント（12.7） | 12.4 の目標, P-14 |


# 15. 要件トレーサビリティ

## 15.1. 機能要件

| 要件 | 設計 |
| --- | --- |
| FR-BOOK-001 | 6.1.1 `CreateBook`, 11.2 `owl init` |
| FR-BOOK-002 | 6.1.1 B1, 9.1, CHK-INT-10 |
| FR-BOOK-003 | 6.1.1 B2/B3, 6.6 PO2 |
| FR-BOOK-004 | 6.8.7, J11, 6.3.3 |
| FR-BOOK-005 | 7.3, 11.2 `owl status` |
| FR-ACC-001〜002 | 6.1.2（要素・控除科目・通常残高・階層による報告分類）, 付録A |
| FR-ACC-003 | 6.1.2 A4/A5 |
| FR-ACC-004 | 6.1.2 A6 |
| FR-ACC-005 | 6.1.2 `accountSummary`, 6.8.6, 6.13.5 |
| FR-EVD-001〜002 | 6.3.1, E1, 9.5 |
| FR-EVD-003 | 6.3.4, E4, CHK-EVD-01 |
| FR-EVD-004 | 6.3.2 |
| FR-EVD-005 | 6.13.3（証憑を起点とする派生方向の探索） |
| FR-EVD-006 | 6.3.1 E2/E3 |
| FR-EVD-007 | 6.3.3, CHK-EVD-03 |
| FR-EVD-008 | 6.3.4, CHK-EVD-02/04 |
| FR-IMP-001 | 6.4, 6.4.3（CSV） |
| FR-IMP-002 | 6.4.1, 6.4.2 `raw`, I1 |
| FR-IMP-003 | 6.4.2（取込元証憑・プロファイル版・行番号・Tx） |
| FR-IMP-004 | 6.4.3 |
| FR-IMP-005 | 6.4.4 |
| FR-IMP-006 | 6.4.2 `ImportResult`, I3 |
| FR-IMP-007 | 6.4.2 `errors`, I4, P-13 |
| FR-IMP-008 | 6.4.4（1 Tx・ファイルハッシュによる冪等） |
| FR-MAT-001 | 6.4.4（事実の重複）, 6.4.2 `Identified` |
| FR-MAT-002 | 6.4.5 |
| FR-MAT-003 | 6.4.4, 6.4.5（自動確定なし） |
| FR-MAT-004 | 6.4.6 `IdentifyObservation` / `RejectCandidate` |
| FR-MAT-005 | 6.4.6 `UnresolveObservation`, 10.2 |
| FR-MAT-006 | CHK-OBS-01/02 |
| FR-EVT-001〜004 | 6.5.1 |
| FR-EVT-005 | 6.5.2 |
| FR-EVT-006 | 5.3 `FactDates` |
| FR-EVT-007 | 6.5.3 F1/F2 |
| FR-EVT-008 | 6.5.3 F3, 6.7.4 `staleDecisions`, 10.2 |
| FR-EVT-009 | 6.5.3, 6.7.1 `NoPosting` |
| FR-POL-001〜005 | 6.6, 付録B |
| FR-POL-006 | 6.6, 6.7.2 D5, CHK-POL-01 |
| FR-POL-007 | 6.6 `rules`, 6.7.5（P1） |
| FR-DEC-001〜006 | 6.7.1 |
| FR-DEC-007〜008 | 6.7.2 D7/D9, 6.7.3, 6.7.5 |
| FR-DEC-009〜011 | 6.7.2 D1/D2, 6.7.4 |
| FR-DEC-012 | 6.6 `framework`, 6.15 `AssetValuation`, 6.16 |
| FR-DEC-013 | 6.7.5（P0 と P1 の区別）, 6.15.2, 6.15.4 |
| FR-JNL-001〜006 | 6.8.2 J1〜J5 |
| FR-JNL-007 | 6.8.4 |
| FR-JNL-008 | 6.8.1 `Origin`, 6.13.4 |
| FR-JNL-009 | 6.8.1 `Manual` |
| FR-JNL-010 | 6.7.3 |
| FR-JNL-011 | 6.8.2 J6 |
| FR-JNL-012 | 5.2 `LineRef` |
| FR-JNL-013 | 6.8.3, J7 |
| FR-JNL-014 | 6.8.1（会計日と転記 Tx） |
| FR-LDG-001〜005 | 6.8.6 |
| FR-LDG-006 | 6.8.6（補助情報）, 6.9, 6.15 |
| FR-OPN-001〜007 | 6.9.1, 6.9.5 |
| FR-OPN-008 | 6.9.4, CHK-INT-09, P-08 |
| FR-CLR-001〜004 | 6.9.2 |
| FR-CLR-005 | 6.9.2（消込元・先・金額・適用日・記録 Tx） |
| FR-CLR-006 | 6.9.3 C2 |
| FR-CLR-007 | 6.9.1（解消側の remaining） |
| FR-CLR-008 | 6.9.5（P1） |
| FR-CLR-009〜010 | 6.9.3 C5/C6 |
| FR-CLR-011 | 6.9.5 `clearingsOf` |
| FR-CLR-012〜013 | 6.9.3 C5/C7 |
| FR-CLR-014 | 6.8.2 J10 |
| FR-CLR-015 | 6.9.3 C1（同一科目内での消込）, 付録A |
| FR-REC-001〜010 | 6.10 |
| FR-AST-001〜003, 005〜015 | 6.15（DEC-013 により初期リリース） |
| FR-AST-004 | 6.15（P2 拡張点） |
| FR-TRC-001 | 5.2 |
| FR-TRC-002〜003 | 5.5, 6.13.1 |
| FR-TRC-004 | 6.13.3 `direction` |
| FR-TRC-005 | 6.13.1 `endedIn` |
| FR-TRC-006〜007 | 6.13.2, CHK-INT-03/14 |
| FR-TRC-010 | 4.3 規則4, 6.14.2 |
| FR-TRC-011〜012 | 6.13.3, 11.2 `trace` |
| FR-TRC-013 | 6.7.4 `explainDecision` |
| FR-TRC-014 | 5.1 `RoundingTrace`, 6.7.1 `Calculation` |
| FR-TRC-020〜023 | 6.12.1 `Figure`, 6.13 |
| FR-TRC-024 | 6.13.3（下流方向） |
| FR-TRC-025 | 6.13.4, 6.3.3 |
| FR-GRP-001〜011 | 6.13.3, 11.4 |
| FR-COR-001〜002 | 6.8.5 |
| FR-COR-003〜005 | 5.4（理由必須）, 6.8.1 `Origin`, 6.13.1 |
| FR-COR-006 | 6.8.2 J8 |
| FR-COR-007〜008 | 10.2 |
| FR-COR-009 | 6.8.5 |
| FR-COR-010 | 6.5.3 F4 |
| FR-PRD-001〜005 | 6.2, 6.8.2 J5 |
| FR-CLS-001〜005 | 7.1, 7.2, 6.11.5 |
| FR-CLS-010〜016 | 6.11.1, 6.11.2 |
| FR-CLS-017〜018 | 6.11.3 |
| FR-CLS-019 | 6.11.4 |
| FR-RPT-001〜008 | 6.12.1, 6.12.2 |
| FR-RPT-010〜015 | 6.12.1, 6.12.4 |
| FR-RPT-016〜017 | 6.12.3 |
| FR-RPT-018 | 6.12.1 `ReportHeader` |
| FR-DIF-001〜010 | 6.14.4 |
| FR-HIS-001〜002 | 6.14.2 |
| FR-HIS-003〜004 | 6.14.3 |
| FR-HIS-005 | 6.14.2, 9.7 |
| FR-HIS-010〜012 | 6.14.3 |
| FR-VER-001, 003 | 6.14.1 |
| FR-VER-002 | 6.14.4 |
| FR-VER-004〜005 | 9.7, CHK-HIS-01 |
| FR-VER-006 | 9.4, CHK-INT-04 |
| FR-DST-001〜010 | 9.8 |
| FR-TAX-001〜008 | 6.16 |
| FR-EXP-001〜006 | 10.4 |
| FR-INT-001〜004 | 10.4 |

## 15.2. UX・データ・非機能要件

| 要件 | 設計 |
| --- | --- |
| UX-001〜003 | 11.1, 11.2 |
| UX-004〜005 | 7.3 |
| UX-006〜009 | 11.1, 11.4 |
| UX-010 | 10.2 |
| UX-011 | 10.2, 11.1 `--json`, 11.6 |
| UX-012 | 5.7, 11.5 |
| UX-013〜015 | 11.2 `find`/`show`, 11.3, 5.2 |
| UX-016 | 5.6, 7.3 |
| UX-017 | 6.4.5, 6.7.2 D9, 6.7.2（処理区分の推定） |
| UX-018 | 6.7.2（既定理由）, 10.1（一括操作） |
| 17.3〜17.7 | 11.4 |
| DR-001〜004 | 5.1 |
| DR-010〜013 | 5.3 |
| DR-020〜022 | 5.2 |
| DR-030〜031 | 6.8.2 J6, 6.13.1 |
| DR-032 | 1.2 D3, 6.8.6, 6.9.1 |
| DR-040〜043 | 9.1, 9.2, 9.6 |
| NFR-ACC-001〜006 | 12.1, 第7章 |
| NFR-REL-001〜005 | 3.5, 9.3, 12.2 |
| NFR-LOC-001〜004 | 3.4, 9.1, 9.7, 12.3 |
| NFR-SEC-001〜009 | 12.3, 9.4, 9.11 |
| NFR-BKP-001〜005 | 9.9 |
| NFR-PRF-001〜006 | 12.4, 9.10 |
| NFR-MNT-001〜006 | 3, 12.5 |
| NFR-PRT-001〜003 | 12.6 |
| NFR-I18-001〜003 | 12.6 |
| NFR-OSS-001〜004 | 12.7 |

## 15.3. 不変条件

| 不変条件 | 設計上の保証 | 検証 |
| --- | --- | --- |
| INV-001 | J1（`post` 経由のみ） | CHK-INT-01, P-01 |
| INV-002 | J4 | CHK-INT-02 |
| INV-003 | decide での参照確認 | CHK-INT-03 |
| INV-004 | J6（変更コマンドなし）, 追記のみ | CHK-INT-04 |
| INV-005 | J5, C4 | CHK-INT-05 |
| INV-006 | C2 | CHK-INT-06, P-03 |
| INV-007 | J8, J9 | CHK-INT-07, P-02 |
| INV-008 | 6.8.3, 6.4.4, 12.2 | CHK-INT-08, P-04 |
| INV-009 | 12.1 | P-05 |
| INV-010 | 6.13 | P-11, 13.4 |
| INV-011 | 6.3.4 | CHK-EVD-01/02 |
| INV-012 | 6.12（導出） | CHK-INT-15, P-09 |
| INV-013 | 6.14.1, 6.12.3 | P-10 |
| INV-014 | 9.3 | 13.5 |
| INV-015 | 9.8 | CHK-INT-12 |
| INV-016 | B1 | CHK-INT-10 |
| INV-017 | 5.1, J3 | CHK-INT-11, P-12 |

## 15.4. ユースケース・受入基準・テスト要件

| 要件 | 設計 |
| --- | --- |
| UC-001〜015 | 10.1 |
| AC-001〜056 | 13.7（対応表 `test/Acceptance/Coverage.md`）, 14 |
| AC-057〜065 | 6.15.6, 13.7, 14 M6 |
| 25.7 | 13.7（筋書きテスト） |
| 23.1〜23.7 | 13.1〜13.8 |
| 24.3（P0 機能） | 4.1 の「初期」列, 11.2 の「優先」列 |
| 第29章（DEC-001〜023, 29.1〜29.3） | 第2章 |


# 付録A 標準勘定科目 `jp-sole-proprietor`

IFRS の財務諸表の要素を根とする階層型科目体系（DEC-010）。コードの桁数が階層を表す（1 桁：要素、2〜3 桁：集計科目、4 桁：転記科目）。表示区分の名称は IAS 1 の表示項目を参照し、転記科目は個人事業主の日本の実務で一般的な名称とする。

| コード | 科目 | 種類 | 控除 | 未消込管理 | 照合 |
| --- | --- | --- | --- | --- | --- |
| 1 | 資産 | 要素 | | | |
| 10 | 　流動資産 | 集計 | | | |
| 101 | 　　現金及び現金同等物 | 集計 | | | |
| 1011 | 　　　現金 | 転記 | | | |
| 1012 | 　　　普通預金 | 転記 | | | ✓ |
| 102 | 　　営業債権及びその他の債権 | 集計 | | | |
| 1021 | 　　　売掛金 | 転記 | | ✓ | |
| 1022 | 　　　未収入金 | 転記 | | ✓ | |
| 103 | 　　その他の流動資産 | 集計 | | | |
| 1031 | 　　　前払金 | 転記 | | ✓ | |
| 1032 | 　　　前払費用 | 転記 | | | |
| 1033 | 　　　仮払金 | 転記 | | ✓ | |
| 11 | 　非流動資産 | 集計 | | | |
| 111 | 　　有形固定資産 | 集計 | | | |
| 1111 | 　　　工具器具備品 | 転記 | | | |
| 1112 | 　　　車両運搬具 | 転記 | | | |
| 1119 | 　　　減価償却累計額 | 転記 | ✓ | | |
| 2 | 負債 | 要素 | | | |
| 20 | 　流動負債 | 集計 | | | |
| 201 | 　　営業債務及びその他の債務 | 集計 | | | |
| 2011 | 　　　買掛金 | 転記 | | ✓ | |
| 2012 | 　　　未払金 | 転記 | | ✓ | |
| 2013 | 　　　未払費用 | 転記 | | | |
| 2014 | 　　　預り金 | 転記 | | | |
| 202 | 　　借入金（流動） | 集計 | | | |
| 2021 | 　　　短期借入金 | 転記 | | | |
| 203 | 　　その他の流動負債 | 集計 | | | |
| 2031 | 　　　前受金 | 転記 | | ✓ | |
| 2032 | 　　　仮受金 | 転記 | | ✓ | |
| 21 | 　非流動負債 | 集計 | | | |
| 211 | 　　借入金（非流動） | 集計 | | | |
| 2111 | 　　　長期借入金 | 転記 | | | |
| 3 | 資本 | 要素 | | | |
| 30 | 　元入金及び事業主勘定 | 集計 | | | |
| 3001 | 　　元入金 | 転記 | | | |
| 3002 | 　　事業主貸 | 転記 | ✓ | | |
| 3003 | 　　事業主借 | 転記 | | | |
| — | 　繰越利益（導出） | 報告上の導出行 | | | |
| 4 | 収益 | 要素 | | | |
| 40 | 　売上収益 | 集計 | | | |
| 4001 | 　　売上高 | 転記 | | | |
| 41 | 　その他の収益 | 集計 | | | |
| 4101 | 　　雑収入 | 転記 | | | |
| 4102 | 　　固定資産売却益 | 転記 | | | |
| 5 | 費用 | 要素 | | | |
| 50 | 　売上原価 | 集計 | | | |
| 5001 | 　　仕入高 | 転記 | | | |
| 51 | 　販売費及び一般管理費 | 集計 | | | |
| 5101 | 　　租税公課 | 転記 | | | |
| 5102 | 　　荷造運賃 | 転記 | | | |
| 5103 | 　　水道光熱費 | 転記 | | | |
| 5104 | 　　旅費交通費 | 転記 | | | |
| 5105 | 　　通信費 | 転記 | | | |
| 5106 | 　　広告宣伝費 | 転記 | | | |
| 5107 | 　　接待交際費 | 転記 | | | |
| 5108 | 　　損害保険料 | 転記 | | | |
| 5109 | 　　修繕費 | 転記 | | | |
| 5110 | 　　消耗品費 | 転記 | | | |
| 5111 | 　　減価償却費 | 転記 | | | |
| 5112 | 　　外注工賃 | 転記 | | | |
| 5113 | 　　地代家賃 | 転記 | | | |
| 5114 | 　　支払手数料 | 転記 | | | |
| 5199 | 　　雑費 | 転記 | | | |
| 52 | 　金融費用 | 集計 | | | |
| 5201 | 　　支払利息 | 転記 | | | |
| 53 | 　その他の費用 | 集計 | | | |
| 5301 | 　　固定資産除売却損 | 転記 | | | |

借入金の返済管理（FR-CLR-015）は、P1 で未消込管理の対象とすることを検討する。利用者は初期設定後に科目を追加・移動・無効化できる。


# 付録B 既定会計方針 `owl-jp-ifrs-oriented@1`

| 項目 | 内容 |
| --- | --- |
| 参照基準 | Full IFRS（DEC-012）。準拠の主張：なし |
| 処理区分ごとの参照 | 認識・測定一般：概念フレームワーク／表示：IAS 1／方針・見積り・誤謬：IAS 8／有形固定資産・減価償却・処分：IAS 16／収益（単純な引渡し時点の認識に限る）：IFRS 15 |
| 機能通貨 | JPY（最小単位 1 円） |
| 会計処理の基礎 | 発生主義（DEC-011） |
| 測定基礎 | 取得原価（DEC-011）。公正価値等による測定は手動判断 |
| 端数処理 | 円未満切捨て（`Down`） |
| 資産計上の重要性基準 | 100,000 円。これ以上の資源取得は `CapitalizePPE` を検討対象として提示する（判断は利用者） |
| 減価償却 | 定額法、使用可能日の属する月から月割、残存価額 0 を既定値とする（DEC-013） |
| 証憑要求 | 確定した手動記録の事実、期首残高、手動仕訳 |
| 判断規則 | なし（利用者が版を改訂して追加する。P1） |
| 対応する処理区分 | Expense, CapitalizePPE, RecognizePayable, RecognizeReceivable, RecognizeRevenue, SettleOpenItem, TransferFunds, OwnerEquity, Borrow, Repay, NoEntry, Depreciate, Dispose |
| 未対応（手動判断・制約表示） | 減損、再評価、構成部分別償却、定額法以外の償却、リース、外貨換算、棚卸資産評価、複雑な収益認識、引当金、税効果、公正価値測定 |


# 付録C ドメインイベント一覧

| コンテキスト | イベント |
| --- | --- |
| Book | BookCreated, BookSettingChanged, AccountAdded, AccountRenamed, AccountMoved, AccountDeactivated, AccountReactivated |
| Period | FiscalYearAdded |
| Evidence | EvidenceRegistered, EvidenceSuperseded, EvidenceWithdrawn, EvidenceLinked, EvidenceUnlinked, EvidenceWaived, EvidenceWaiverRevoked |
| Ingestion | StatementImported（取込結果・観測情報・プロファイルの写しを含む）, ObservationIdentified, MatchCandidateRejected, ObservationMarkedDuplicate, ObservationIgnored, ObservationUnresolved |
| Fact | FactRecorded, DraftFactEdited, DraftFactDiscarded, FactConfirmed, FactRevised, FactRetracted, FactsLinked, FactLinkRevoked |
| Policy | PolicyVersionAdopted（判断規則を含む） |
| Decision | DecisionProposed, DecisionConfirmed, DecisionProposalWithdrawn, DecisionSuperseded |
| Ledger | JournalDrafted, JournalDraftEdited, JournalDraftDiscarded, JournalPosted |
| Clearing | ClearingRecorded, ClearingCancelled |
| Reconciliation | ReconciliationStarted, ItemsPaired, ItemsUnpaired, DifferenceJustified, ReconciliationConfirmed |
| Closing | PeriodClosed, PeriodReopened, FiscalYearClosed, FiscalYearReopened |
| Reporting | ReportFinalized |
| Asset | ResourceRegistered, AssetValuationEstablished, AssetEstimateRevised, AssetDisposed |
| 例外削除 | Redacted |

取消・訂正は専用のイベントを持たない。`JournalPosted` の `origin`（`ReversalOf` / `CorrectionOf`）で表す。これにより「確定仕訳を変更するイベント」が存在しないことを型で保証する（J6）。タグ・コミット等の保存の履歴は Git が持ち、イベントにしない。


# 付録D エラーコード

形式：`E-<コンテキスト>-<3桁>`。コードは一度公開したら意味を変えない。`E-STO`・`E-GIT` は `InfrastructureError`、それ以外は `DomainError` または CLI の引数エラーである（3.5）。以下は代表例であり、全件は詳細設計で定める。

| コード | 名称 | 対応する不変条件・要件 |
| --- | --- | --- |
| E-SHR-001 | UnsupportedCurrency | DR-003 |
| E-SHR-002 | AmbiguousId | 5.2 |
| E-SHR-003 | UnknownId | INV-003 |
| E-ACC-001 | DuplicateAccountCode | A1 |
| E-ACC-002 | NotPostable | A3 |
| E-ACC-003 | AttributeLocked | A5 |
| E-ACC-004 | AccountInUse | A6 |
| E-PRD-001 | OverlappingFiscalYear | PR1 |
| E-PRD-002 | DateOutsideFiscalYears | PR3 |
| E-EVD-001 | DuplicateEvidence | E1 |
| E-IMP-001 | AlreadyImported | FR-IMP-005 |
| E-IMP-002 | ProfileMismatch（必須列の欠落等） | FR-IMP-004 |
| E-MAT-001 | TargetRetracted | I2 |
| E-EVT-001 | ConfirmedFactImmutable | F1 |
| E-EVT-002 | ReasonRequired | F6 |
| E-POL-001 | RetroactivePolicy | PO2 |
| E-DEC-001 | UnsupportedTreatment（manual 未指定） | D5 |
| E-DEC-002 | AlreadySuperseded | D2 |
| E-JNL-001 | Unbalanced | J1 |
| E-JNL-002 | CurrencyMismatch | J3 |
| E-JNL-003 | UnknownAccount | J4 |
| E-JNL-004 | InactiveAccount | J4 |
| E-JNL-005 | PeriodClosed | J5 |
| E-JNL-006 | DuplicatePostingKey | J7 |
| E-JNL-007 | AlreadyReversed | J8 |
| E-JNL-008 | HasActiveClearings | J10 |
| E-JNL-009 | PossibleDuplicate | 6.8.3 |
| E-CLR-001 | OverClearing | C2 |
| E-CLR-002 | AccountOrRoleMismatch | C1 |
| E-CLR-003 | AppliedBeforeOrigin | C3 |
| E-CLR-004 | AppliedInClosedPeriod | C4 |
| E-CLR-005 | AlreadyCancelled | C5 |
| E-REC-001 | AlreadyPaired | R1 |
| E-AST-001 | NotCapitalized | AS1 |
| E-AST-002 | NotAvailableForUse | AS2 |
| E-AST-003 | AlreadyDisposed | AS6 |
| E-CLS-001 | CloseBlocked | FR-CLS-011 |
| E-CLS-002 | Unacknowledged | FR-CLS-012 |
| E-CLS-003 | AlreadyClosed | FR-CLS-015 |
| E-CLS-004 | PreviousPeriodOpen | 6.11.2 |
| E-CLS-005 | ReopenOrder | CL2 |
| E-RED-001 | NotRedactable | 9.11 |
| E-HIS-001 | UnknownRef | 6.14.1 |
| E-STO-001 | Locked | 9.3 |
| E-STO-002 | UnsupportedFormat | DR-043 |
| E-STO-003 | TxModified（更新拒否） | FR-VER-006 |
| E-STO-004 | Diverged（更新拒否） | FR-DST-007 |
| E-STO-005 | WriteFailed（容量不足等） | NFR-REL-002 |
| E-GIT-001 | GitNotFound | 9.7 |
| E-GIT-002 | GitCommandFailed | 9.7 |
| E-GIT-003 | UncommittedChanges（backup） | 9.9 |
| E-CLI-001 | InvalidArgument | 11.6 |
| E-CLI-002 | ConfirmationRequired | UX-011 |

---

以上
