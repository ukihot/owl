# OWL 開発の約束事

ローカルファーストな会計 CLI「OWL」（Haskell）。理念は "Accounting you can explain."（証憑から数字まで、理由が追える会計）。

## 1. 文書と優先順位

- 要件定義書：`docs/requirements.md`（v1.1）。基本設計書：`docs/basic-design.md`（v0.1、**全面承認済み**）。実装は基本設計書に従う。
- 要件間に食い違いがある場合は、承認された最新の変更決定（要件定義書 31.1 の REQ-CHG-*）を優先する。採用仕様を変えたら、関連する機能要件・適用範囲・優先度・受入基準を併せて更新する（REQ-CHG-003）。
- 確定済みの優先度：固定資産管理（基本管理・定額法による償却額の自動計算と償却仕訳の生成・見積り履歴・売却・除却）は P0。自動償却は「計算と仕訳の生成」であり、利用者の確認なしの確定は行わない。会計判断の記録・方針管理・組込みの決定論的計算は P0、利用者定義の判断規則・自動提案・定型取引の自動判断は P1、汎用ルールエンジンと AI による会計判断は P3。

## 2. ツールチェーン（固定）

- GHC 9.14.1 / cabal 3.18.2.0 / HLS 2.15.0.0（ghcup）。`cabal.project` の `with-compiler` と `index-state`、`cabal.project.freeze` で固定している。勝手に変えない。
- `default-language: GHC2024`、`OverloadedStrings`、`-Wall` ほか警告ゼロを保つ。
- テストは `cabal test`。テストの main（`test/Main.hs`）で標準出力を UTF-8 に固定している（Windows コンソールで日本語のテスト名が落ちるため）。

## 3. アーキテクチャ

- 層と配置：

  ```
  src/Owl/
    Interface/          プレゼンテーション（CLI）
    Application/        Command の入口
      Command/          ハンドラ：必要な状態の読込 → ドメインの判断 → 一連のイベントの原子的な保存
      Port/             リクエスト DTO（プレゼンテーションから）とレスポンス DTO（ドメインの結果から）への詰め替え
    Query/              Query の入口と読み取りモデル（アプリケーション層と同じ高さ）。検索・集計・複雑なフィルタもここ
    Domain/             Command 側の業務判断（純粋）。集約・decide・ドメインサービス
    Infrastructure/     IO（永続化・Git・乱数・時計）
  ```

- アプリケーション層は**ユースケースごとに 1 モジュール**とし、まとめファイル（`Handlers.hs`・`Request.hs` など）を作らない。ユースケースを足すときは `Port/<コンテキスト>/<ユースケース>.hs`（リクエスト・レスポンス DTO）と `Command/<コンテキスト>/<ユースケース>.hs`（ハンドラ）を 1 つずつ足し、テストも同じ単位で `test/Owl/Application/Command/<コンテキスト>/<ユースケース>Spec.hs` に置く。共通部分だけを `Command/{Env,Error,Run}`・`Port/Resolve/{Error,Value,Reference,Input}` に置く（`Input` は複数のユースケースが共有する入力：事実の内容・仕訳明細・会計判断）。
- 応答に含める短縮 ID は、確定後の帳簿内で一意になる表示形式（`display*In`）で返す。
- Command も Query も入口（ハンドラ）は Domain の外にある。ただし **Command 側の業務判断はドメイン層だけが担う**。ハンドラは状態の読込・調整・原子的な保存だけを行い、業務規則を持たない。
- Domain は IO・例外・時計・乱数を持たない。Domain は Application・Query・Interface・Infrastructure を import しない。
- 正本は追記のみのドメインイベント列（Event Sourcing）。`decide :: … -> Command -> State -> Either [Error] [Event]` で検証し、`applyEvent` は検証せず状態に反映するだけ（全域関数）。
- 残高・未消込残高・会計グラフは保存せず導出する。
- 履歴・タグ・複製・統合・バックアップは Git に任せ、再実装しない。
- ドメインイベント（`JournalPosted` などシステム内の状態変化）と、経済的事実（`BusinessEvent`：現実世界で起きた事実）は別の概念として扱う。

### CQRS：説明可能性のための読み取りモデル

イベントソーシングは記録の手段であり、それだけでは説明可能にならない。**説明可能性は読み取りモデルで実現する。**

- **書き込み側（Command）**：集約・`decide`・ドメインサービス。不変条件を守ることだけに責任を持ち、`Either [Error] [Event]` を返す。問い合わせ用の機能（一覧・集計・説明）を集約に持たせない。不変条件の検証に必要な最小限の状態だけを持つ。
- **読み取り側（Query）**：同じイベント列から射影（projection）で構築するモデル。利用者の問い（「この数字はどこから来たか」「なぜこの残高か」「何によって決済されたか」「いつ・誰が・なぜ変えたか」）に答える形で設計する。
- 読み取りモデルの結果は、答え（金額・状態）だけでなく**根拠**を必ず含む：構成要素と寄与額、由来となった記録の識別子、適用した規則・方針・計算過程、取消・訂正された記録とその理由、記録した Tx。根拠を辿れない場合は不足として明示する。
- 過去の時点の問いに答えられるようにする（会計日軸と記録軸、設計書 6.14.3）。現在の関係を過去にもあったかのように見せない。
- 書き込み側は読み取りモデルに依存しない（検証に読み取りモデルを使わない）。読み取りモデルは書き込み側のイベントにだけ依存する。
- モジュール：書き込み側の判断は `Owl.Domain.<コンテキスト>`、その入口は `Owl.Application.Command.*`、読み取り側は `Owl.Query.*`。判断と射影は純粋関数でテストする。

## 4. DDD の責務配置

- **エンティティに振る舞いを持たせる**（モデル貧血を防ぐ）。自分の状態だけで判断できる規則・状態遷移・計算・自己検証はエンティティのメソッドにする。
- **単一エンティティが持つと不自然な機能、複数の集約にまたがる処理はドメインサービスへ委譲する**（例：`PostingService` は科目表・会計期間・他の仕訳を読む検証を持つ）。
- `decide` はコマンドをエンティティのメソッドとドメインサービスに振り分けるだけで、業務規則を持たない。
- アプリケーション層から使いやすい API にし、アプリケーション層に業務ロジックを染み出させない。
- **集約をまたぐ整合性規則はドメインサービスの純粋関数で判断する**（例：有効な消込がある仕訳の取消（J10）は、消込の取消と仕訳の取消を一つの判断として `decideCorrection` が決める）。内部では各集約の `decide` を再利用し、仮の状態を順に作って全体を検証し、すべて成功したときだけ全イベントを返す。
- 集約横断の規則を、別の経路（例：単独の `Reverse`）から迂回できないようにする。単独の操作でも同じ規則で拒否し、関連する記録まで取り消す操作は利用者が明示的に要求したときだけ行う。
- 集約横断の処理のために集約を統合しない。Saga・Process Manager・非同期イベントバスも使わない。ローカルファーストな構成では、同期的な判断と原子的な保存で足りる。
- 一つの操作から生じた複数のイベントは、共通の相関 ID（Tx・CorrelationId）で関連付け、訂正の経緯を追跡できるようにする。関連付けのためだけに新しい集約を作らない。
- **集約の境界を型で守る**：集約ルートと子エンティティの構成子は公開しない。子は集約ルートのメソッド経由でしか作成・変更・削除できず、各メソッドはまずルートの状態を確かめる。確定済みの記録を変更するコマンド・イベントは作らない（訂正は新しい記録で行う）。

## 5. エラー処理

| 分類 | 表現 | 処理 |
| --- | --- | --- |
| `DomainError`（業務上の失敗） | ADT ＋ `Either`／複数の違反は集めて返す（`Validation`） | 利用者に原因と修正方法を示す |
| `InfrastructureError`（環境の失敗） | Infrastructure で IO 例外から変換した ADT | 帳簿を変えず中断し、復旧方法を示す |
| 実行時例外（不具合） | `Control.Exception` | 最上位でだけ捕捉し安全に停止。非同期例外は握り潰さない |

ドメイン層で `error`・`throw`・`undefined`・部分関数を使わない。

## 6. 命名規則

### 型

| ドメイン概念 | 命名規則 | 例 |
| --- | --- | --- |
| Entity | 接尾辞なし | Account, FixedAsset |
| Aggregate Root | 接尾辞なし | JournalEntry, Ledger |
| Value Object | 接尾辞なし | Money, AccountingPeriod |
| Identifier | `*Id` | AccountId, EntryId |
| Enumeration | `*Type` / `*Kind` | AccountType, TransactionKind |
| State | `*State` | AssetState, LedgerState |
| Status | `*Status` | EntryStatus, PeriodStatus |
| Domain Event | 過去分詞 | EntryPosted, AssetAcquired |
| Domain Error | `*Error` | EntryError, DepreciationError |
| Domain Service | `*Service`（必要な場合のみ） | DepreciationService |
| Repository | `*Repository` | AccountRepository |
| Policy | `*Policy` | RecognitionPolicy |
| Rule | `*Rule` | RecognitionRule |
| Specification | `*Spec` | AccountSpec |
| Strategy / Method | `*Method` | DepreciationMethod |
| Calculation Result | `*Result` | DepreciationResult |
| Snapshot | `*Snapshot` | LedgerSnapshot |
| Read Model（読み取り側） | `*View` | OpenItemView, StatementView |
| 説明（根拠付きの回答） | `*Explanation` | BalanceExplanation, DecisionExplanation |
| 横断イベント | `DomainEvent` | 各コンテキストのイベントの和 |

### 関数

| 役割 | 命名規則 | 例 |
| --- | --- | --- |
| 生成・スマートコンストラクタ | `mk*` | mkMoney |
| 業務上の新規作成 | `create*` | createAccount |
| 業務上の状態遷移 | 業務動詞 | postEntry, closePeriod |
| 検証 | `validate*` | validateEntry |
| 状態判定 | `is*` | isBalanced |
| 可否判定 | `can*` | canPostEntry |
| 保有・包含判定 | `has*` | hasTransactions |
| 計算 | `calculate*` | calculateDepreciation |
| 導出 | `derive*` | deriveBalance |
| 変換 | `to*` / `from*` | toMinorUnits |
| 検索 | `find*` | findAccount |
| 規則の適用 | `apply*` | applyRecognitionRule |

ドメイン層では `update`・`process`・`handle`・`execute` のような抽象的な動詞を避ける。

### 原則と補足

**命名規則はドメインの意味を明確にするためのものであり、ドメインモデルの構造を強制するものではない。**

- Entity・Aggregate Root・Value Object は、原則として業務上の自然な名称を使う（例：`Side` は識別子による同一性を必要とせず値そのものに意味があるので、`SideType` にしない）。
- `*State` は集合を表す接尾辞ではなく、状態遷移の対象となる状態表現（イベントの適用で構築される現在状態）に使う。
- 集約ルート（例：帳簿という業務概念の `Ledger`）と、その状態表現（`LedgerState`）・特定時点の保存（`LedgerSnapshot`）・イベント（`LedgerEvent`）は区別する。ただし状態表現が集約の状態を完全に表すなら、同じ実質の型を二重に定義しない。
- イベントの反映には `applyEvent` を使う（既に起きた事実の反映）。業務規則の適用には `applyRule` または `apply<規則名>` を使う（新たな判断の導出）。
- 命名規則への適合だけを目的とした型の分割・ラッピングは禁止する。

## 7. 値と識別子の責務

- `Money` は正確な金額の保持と演算だけを担う（`Integer` の最小通貨単位）。途中計算は `Rational`、丸めは一度だけ行い、丸め前の値・結果・方式を記録する。最終期の端数調整や按分などの会計固有の処理は、減価償却・充当などのドメインが持つ。
- `Positive` は正の金額だけを表す（仕訳明細・消込金額）。`Money` 自体は正・零・負を許す。
- 識別子：`parseId`（正式な UUID 文字列の解析）／`generateId`（UUIDv7 の生成。バージョン・バリアントは生成側でテスト）／`displayId`（表示用の短縮 ID）／`resolveId`（短縮 ID を一意な正式 ID へ解決し、候補が複数あれば曖昧として拒否）。誤った仕訳や証憑を参照することは絶対に避ける。

## 8. TDD の進め方

1. **RED**：テストを先に書き、未実装（スタブ）の状態で**落ちることを必ず確認する**。テストランナーの異常終了などで件数が欠けていないかも確かめる。
2. **GREEN**：テストを通す最小の実装を書く。
3. **REFACTOR**：責務配置（§4）と命名（§6）を整え、以下の観点でテストと実装を自己レビューして改善する。振る舞いを変えたら同じサイクル内で直す。REFACTOR の最後に一度だけ fourmolu（設定は `fourmolu.yaml`）で `src/` と `test/` を整形し、テストが通ることを確認する。

正常系だけでなく、**異常系テストを大量に書く**。集約ルートを経由しない子エンティティの更新ができないことも検証する。

### テストの自己レビュー観点

- **空虚な成功を防ぐ**：性質テストは有効な入力と無効な入力を混ぜて生成し、`cover` / `checkCoverage` で受理・拒否それぞれの割合を保証する。
- **安全性と完全性の両方**：不正なものを拒否するだけでなく、正当なものを拒否しないことも検証する。
- **結果だけでなく経緯を検証する**：残高がゼロになるだけでなく、元の記録が保持され、関係（取消・訂正）と理由が残っていることを確かめる。空の集合に対する `all` で成功しないよう、存在も確認する。
- **性質を混ぜない**：結合則と交換則、正確性などを別々のテストにする。境界値・巨大値（`Int64` を超える金額など）は明示的なテストも足す。
- **部分関数・部分パターンを避ける**：`let Just`、`head`、`error` に頼るヘルパーを使わず、失敗理由が分かる形にする。
- **orphan instance を作らない**：`Arbitrary` を足す代わりに `forAll` を使う。
- **最初から通ったテストは変異テストで確かめる**：実装を意図的に壊し、テストが落ちることを確認してから元に戻す。
- テスト名には要件 ID・不変条件 ID（例：`J1 FR-JNL-003`）を含める。

## 9. 作業上の注意

- Windows の Bash ツールの heredoc はバックスラッシュを 1 段減らす。Haskell のラムダ（`\x ->`）を含むコードを Python で書き換えるときは、スクリプトをファイルに書いてから実行する。
- 変異テストなどでソースを一時的に書き換えたら、中断された場合も含め、必ず元に戻ったことを確認する。
- コミットは指示があるまで行わない。
