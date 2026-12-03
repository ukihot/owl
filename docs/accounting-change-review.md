# OWL 会計差分管理 設計レビュー（Phase 1）と改修計画

| 項目 | 内容 |
| --- | --- |
| 作成日 | 2026-12-03 |
| 対象 | main（1b8ce6f）と未コミットのアプリケーション層（64 ユースケース、テスト 726 件） |
| 状態 | 修正指示付きで承認済み。修正後の設計は [accounting-change-design.md](accounting-change-design.md) |
| 入力 | 「OWL 会計差分管理アーキテクチャの設計レビューおよび改修依頼」、要件定義書 v1.1、基本設計書 v0.1 |

---

## 0. 結論

1. **証憑・経済的事実・会計判断・仕訳・確定報告は、既に別々の概念として実装されている。** 作り直す必要はない。7 原則のうち 1・2・3・5 の土台はある。
2. **不足は次の 5 点に集中している。**
   - 変更の会計的な分類
   - 過年度誤謬と修正再表示
   - 報告版の公表・提出の記録
   - 重要性判断
   - 読み取りモデル（追跡・影響・過去時点）

   いずれも既存の集約を拡張し、Query を足せば実現できる。新しい集約は要らない。
3. **SQLite を正本にする方針には反対する（§3.1）。**
   - 承認済みの DEC-004（JSON を正本）・DEC-007（Git による履歴）・DEC-008（Git による統合）と正面から矛盾する。
   - 推奨は「JSON の Tx を正本のまま維持し、性能上必要になった時点で、SQLite を再構築可能な索引として足す」こと。
   - 永続化はまだ実装していない（Infrastructure は UUID 生成だけ）。どちらを選んでもドメイン層には影響しないので、決定だけをお願いしたい。
4. **Event Sourcing の扱いは変えなくてよい。** 依頼の方針（会計上重要な変更だけを追記し、ビューは再構築する）と現行設計は、実質的に同じである（§3.2）。

---

## 1. 現状分析

### 1.1 実装状況

| 層 | 状態 |
| --- | --- |
| Domain | 14 コンテキスト、約 8,000 行。すべて純粋関数で、各集約が `decide` と `applyEvent` を持つ |
| Application | 64 ユースケース。純粋で、保存すべき Tx を返すところまで |
| Query | `OpenItemView` だけ |
| Infrastructure | UUIDv7 の生成だけ。永続化・Git 連携・CLI は未実装 |
| テスト | 726 件。すべて成功し、警告はない |

### 1.2 現行のドメインモデル

```
 Evidence ◄── EvidenceLink / Waiver ── 事実・判断・仕訳 等（任意の記録）
 Ingestion: ImportBatch ─► Observation ──Identifies──► BusinessEvent（経済的事実）
                                                         │ revisions：版 1..n、版ごとの理由
                                                         │ FactLink：Settles / Returns / Refunds / RelatedTo
                                                         │ status：Draft / Confirmed / Retracted
 Policy: PolicyVersion（effectiveFrom、framework = Full IFRS 参照・準拠主張なし）
            │ 判断の effectiveOn に適用される版
            ▼
 AccountingDecision
   subjects・basedOn（判断時点の事実の版番号）・kind・treatment・outcome・reason
   estimates・calculation・actor・decidedOn・effectiveOn・manual
   status：Proposed / Confirmed / Superseded / Withdrawn
            │ origin = FromDecisions
            ▼
 JournalEntry
   Draft / Posted
   origin：FromDecisions / Manual / ReversalOf / OpeningBalance
   postingKey・reversedBy
     ├─► Clearing（充当）
     ├─► Reconciliation（照合）
     └─► Asset（resource 付きの明細、EstimateVersion → Estimate 判断）
            │ 確定明細（LineId）
            ▼
 FinalizedReport
   spec：kind・range・basis・at（基準 Tx）・specVersion
   Statement：figures（寄与明細付き）・policies・limitations
   digest
            ▲
 PeriodClose
   月次・年次、checks・acks・policies・reports
   status：Active / Reopened
```

### 1.3 現行のデータフロー

```
Request DTO ─(Port/Resolve：短縮 ID・科目コードの解決)→ BookCommand
  → Book.decide（各集約の decide とドメインサービス。他集約は読み取りのみ）
  → [DomainEvent]
  → commitCommands：TxHeader（book, tx, parent, actor, recordedAt）を作り applyTransaction
  → Committed（保存は Infrastructure の責務。未実装）
```

- **導出するもの：** 残高・未消込残高・帳簿価額・財務諸表は保存せず、確定明細から導出する。導出する関数は `Reporting.report`、Clearing、`Asset.schedule`。
- **再現：** 状態は Tx 列の再生で得る。報告の再現確認（`verifyReport`）は、基準 Tx の時点の状態で再計算し、digest を比べる。

### 1.4 現行の変更・訂正処理

| 対象 | 操作 | 元の記録 | 理由 | 備考 |
| --- | --- | --- | --- | --- |
| 事実 | `ReviseFact` | 版として残る | 必須 | **誤りの訂正か、新しい情報かを区別しない** |
| 事実 | `RetractFact` | `Retracted` として残る | 必須 | 実在しなかった記録に使う。返品・返金は新しい事実として記録する（F4） |
| 事実の関係 | `RevokeFactLink` | 残る | 必須 | |
| 判断 | `SupersedeDecision` | `Superseded` として残る | 必須 | **変更の種類（方針変更・見積り変更・誤り）を区別しない**。仕訳は自動で取り消さない |
| 見積り | `ReviseEstimate` | 見積りの版と、判断の改訂として残る | 必須 | 将来に向かって適用する（AS5） |
| 方針 | `AdoptPolicyVersion` | 版を追加する | 必須 | 締め済み期間への遡及は禁止（PO2）。**遡及適用を表現できない** |
| 仕訳 | `ReverseJournal` / `ReverseWithClearings` | 残る。`reversedBy` が付く | 必須 | **反対仕訳しかない。** 設計書 6.8.5 の訂正仕訳（`Correct`）は未実装。締め済み期間の訂正を区別しない（FR-COR-009 未実装） |
| 消込 | `CancelClearing` / `CorrectClearing` | 残る | 必須 | |
| 締め | `ReopenClose` | `Reopened` として残る | 必須 | 再締めは新しい締め記録になる |
| 報告 | `FinalizeReport` | 変更できない | — | 同じ仕様・同じ基準 Tx で再確定すると、既存の報告を返す |

確定した記録を削除・上書きするコマンドは存在しない。編集・破棄できるのは下書きだけである。

### 1.5 現行の永続化方式

- **設計（承認済み、基本設計書 9 章）：**
  - 帳簿ディレクトリが Git リポジトリになる。
  - 1 つの Tx を 1 つの JSON ファイルとして追記する。
  - 証憑は SHA-256 の内容アドレスで保存する。
  - 状態キャッシュは `.owl/cache/` に置き、いつでも再構築できる。
- **実装：** 未着手。
- **DB 実装のドメインへの漏れ出し：** 起こり得ない。DB が存在せず、ドメイン層は IO を持たない。

---

## 2. 今回の原則との適合状況

### 2.1 依頼 §8 の確認事項

| 確認事項 | 判定 | 根拠 |
| --- | --- | --- |
| Economic Fact に相当する概念 | ある | `BusinessEvent`（[Fact.hs](../src/Owl/Domain/Fact.hs)）。勘定科目・仕訳を持たない |
| 会計判断と仕訳生成の分離 | ある | 判断の確定時に仕訳の下書きを同じ Tx で作る。仕訳を生成できるのは確定した判断だけ（D7） |
| 確定した会計記録の上書き防止 | ある | 構成子を公開せず、変更するコマンドもない（J6）。テストで確認済み |
| 訂正理由の保持 | ある | `Reason` は空を許さない。訂正系のコマンドはすべて理由が必須 |
| 過去時点の状態の再現 | 部分的 | Tx 列の前方部分を再生すれば得られる（`applyTransaction`）。照会（Query）は未実装。認識時点（Known Time）の軸はない |
| 報告版の独立した保存 | 部分的 | `FinalizedReport` が数値・仕様・方針・制約・digest を凍結する。承認・公表・提出の日付、注記、訂正版との関係はない |
| 会計基準ごとの判断の分離 | ない | 枠組みは Full IFRS の参照だけで、元帳も一つ。要件上は将来対応 |
| 仕訳から証憑への追跡 | データはある | 仕訳の origin → 判断の subjects・basedOn → 事実 → 観測情報・EvidenceLink。たどる Query（TraceGraph）は未実装 |
| 証憑から報告物への追跡 | データはある | 上の逆方向。`Figure.contributions` が明細 ID を持つ。Query は未実装 |
| 変更の影響範囲の特定 | 部分的 | `staleDecisions`（事実の改訂 → 判断）だけ。判断 → 仕訳 → 報告への伝播はない |
| DB 実装のドメインへの漏れ出し | ない | DB がない |

### 2.2 7 原則

| 原則 | 判定 | 不足 |
| --- | --- | --- |
| 1 Economic Substance | 部分的 | 事実の改訂が「誤りの訂正」と「新しい情報」を区別しない。契約変更を表す関係がない。後発事象を区別しない |
| 2 Decision Accountability | ほぼ満たす | 判断時点で利用できた情報は、判断の Tx まで再生すれば再現できる（`basedOn` が事実の版を固定している）。不足は変更の種類の分類 |
| 3 Accounting Integrity | 部分的 | 上書き防止は満たす。訂正手段が反対仕訳しかない。締め済み期間の訂正を区別しない |
| 4 Historical Reproducibility | 部分的 | 記録の時点は Tx で再現できる。As-reported は確定報告で一部だけ満たす。As-restated はない |
| 5 Audit Traceability | 部分的 | 参照は揃っている。双方向に探索する Query がない |
| 6 Materiality Accountability | ない | |
| 7 Reporting Integrity | 部分的 | 凍結はある。承認・公表・提出の記録と、版どうしの関係（訂正版・再表示）がない |

---

## 3. 方針そのものへの意見

### 3.1 SQLite を正本にすることには反対する

**承認済みの採用仕様と矛盾する。** 採用するなら REQ-CHG として、関連する要件ごと変更する必要がある（REQ-CHG-003）。

| 採用仕様・設計方針 | 内容 |
| --- | --- |
| DEC-004 | JSON を正本とする |
| DEC-007 | Git で履歴を管理する |
| DEC-008 | Git で統合し、OWL が意味的に検証する |
| DR-040 / DR-041 | 公開されたテキスト形式で保存する |
| 設計 D4 / D8 | 帳簿は一つのディレクトリ。履歴は Git に任せる |

**Git と両立しない。** 単一の `.sqlite` ファイルは Git で差分を取れず、統合もできない。履歴・タグ・バックアップ・分散運用を OWL 自身で作ることになり、「Git の機能を再実装しない」（要件 29.1）に反する。

**SQLite の利点は、現設計で既に得られている。**

| SQLite の利点 | 現設計での代わり |
| --- | --- |
| 原子性 | Tx ファイルの名前変更（設計 9.3） |
| 整合性制約 | `decide`。DB 制約にすると同じ規則を二重に実装することになる |
| 検索・集計 | 再生済みの状態（DEC-019 で 10 万仕訳の規模を評価する計画） |

**対象利用者に合わない。** 想定利用者（要件 2.3.1）は、長期の保有や Plain Text Accounting を重視する。この層には、ツールなしで読めるテキストの正本に価値がある。

**変更単位は既にある。** 依頼 1.2 の「論理的な変更単位」は、既に Tx がそれに当たる。

- Tx が持つもの：一意な ID・親 Tx・主体・記録日時・形式の版。
- イベントが持つもの：対象の識別子と、業務上の効力発生日。

**推奨：**
- 正本は JSON の Tx のまま維持する。
- 性能評価（設計 12.4）で再生が目標を満たさない場合に限り、SQLite を `.owl/cache/` の再構築可能な索引・読み取りモデルの置き場として導入する。
- この形なら、依頼 1.1 が SQLite に求める責務（検索・集計・インデックス）と両立し、1.2（DB ファイルを同期単位にしない）も自然に満たす。
- SQLite を正本にする場合の最小構成は §5 に示す。

### 3.2 Event Sourcing の範囲は変えなくてよい

依頼の方針は「会計上重要な変更は追記し、ビューは再生成し、UI の一時状態はイベントにしない」。現行の設計はこれと同じである。

- **イベントにしているもの：** 会計上の記録と、下書きの編集だけ。
- **イベントにしていないもの：** UI の状態、キャッシュ。

下書きの編集までイベントにしている点は方針より細かい。ただ、破棄した下書きの経緯を残せる利点があり、費用はほとんどない。

### 3.3 変更分類の 9 種は、異なる軸が混ざっている

| 依頼の分類 | 問題 |
| --- | --- |
| Prior Period Error | 「誤謬」に「時期」を掛けたもの。時期は記録から導出できる（元の記録の会計日が締め済み・報告済みの期間か）。利用者に選ばせると、選択と事実が食い違う余地が生まれる |
| Tax Adjustment | 変更理由ではなく、別の観点（税務コンテキスト）の記録 |
| Economic Event | 変更ではなく、新しい記録 |
| Reversal / Cancellation | 理由ではなく、処理の方法 |
| Presentation Change | 記録の変更ではなく、報告仕様・科目体系の変更 |

**提案：**
- 変更理由の型は、訂正系のコマンドにだけ付ける。
- 種類は `ErrorCorrection | NewInformation | EstimateChange | PolicyChange | Reclassification` の 5 つに絞る。
- 「過年度か」「報告済みか」は導出する。

### 3.4 承認者のフィールドは足さない

- 複雑な承認ワークフローは初期リリースの対象外であり（要件 4.4）、利用者は単一である。
- 判断は「提案（Proposed）→ 確定（Confirmed）」の 2 段階で、それぞれ別の Tx の主体として記録される。つまり「判断者」と「確定者」は既に区別できる。
- 報告の承認も、§4.5 の公表イベントの主体として記録される。

### 3.5 認識時点（Known Time）は 3 か所に限る

Known Time をすべての記録に足すと、ほとんどの記録で記録日時と同じ値が重なるだけになる。記録日時との差が意味を持つのは次の 3 か所である。

1. 事実の改訂
2. 後発事象
3. 過年度誤謬の判断（いつ知ったかを、報告の承認日と比べる必要がある）

この 3 か所だけに `knownOn :: Day` を置き、省略時は記録日とする。

### 3.6 複数の会計基準・税務は、境界だけ確認して型は足さない

- 方針には同意する。ただし要件上、税務は P2、複数基準の同時運用は将来対応である。
- 現行の境界は方針と一致している（設計 6.16）。
  - 事実は共有する。
  - 判断と記録は観点ごとに持つ。
  - 税務は Ledger に書き込まない別のコンテキストとする。
- 今は型を足さない。ケース H は、Tax コンテキストを実装するときに行うことを推奨する。

### 3.7 現行設計で変えるべきでない所

- 事実・判断・仕訳の分離と、判断の確定時に仕訳の下書きを同じ Tx で作る形。
- 確定記録の不変性（構成子を公開せず、変更コマンドを作らない）。
- 残高・帳簿価額を保存せず導出すること。
- Tx を変更単位とし、相関 ID としても使うこと。
- 見積り変更を将来に向かって適用すること（AS5）。IAS 8 と企業会計基準第 24 号の扱いに一致する。

---

## 4. Phase 2：ドメイン設計で先に決めること（提案）

### 4.1 Economic Fact と Accounting Decision の境界

- **現状を維持する部分：** 事実は「何が起きたか」（金額・日付・相手・物品）を表す。判断は「それをどう扱うか」（認識・分類・測定）を表す。事実は勘定科目を持たない。
- **F-a 改訂の種類：** 事実の改訂（[Fact.hs:122](../src/Owl/Domain/Fact.hs#L122) の `Revision`）に、`RevisionKind` と `knownOn` を足す。
  - `RevisionKind = CorrectsRecord | AddsInformation`
  - `CorrectsRecord` は「最初から誤っていた」、`AddsInformation` は「当時の版は当時の最善だった」を表す。
  - どちらの場合も確定仕訳は変えず、影響する判断は要再判断（Stale）になる。ここは現行どおり。
- **F-b 契約変更：** 契約変更は新しい事実として記録し、`FactRelationKind` に `Modifies` を足して（新しい事実 → 元の事実）関係付ける。元の事実は改訂しない。
- **後発事象：** 事実の種類ではなく、判断側の分類にする。
  - 修正後発事象は決算日時点の状況の証拠なので、締め済み期間についての判断として扱う。
  - 非修正後発事象は注記だけになる。
  - 報告の注記と承認日が前提になるので、Step 5 以降の P1 とする。

### 4.2 Accounting Decision と Accounting Record の境界

- **現状を維持する部分：** 仕訳は判断の結果である。参照の向きは下流から上流だけで、仕訳は `FromDecisions` で判断を指し、判断は仕訳を指さない。
- **D-a 判断の改訂理由：** `SupersedeDecision` に変更理由（§3.3 の 5 種）を必須にする。旧判断に基づく確定仕訳はそのまま残す。必要な訂正は §4.3 の手段で別に行う（現行どおり、自動では取り消さない）。
- **D-b 重要性判断：** `DecisionKind` に `Materiality` を足し、Decision 集約に載せる。新しい集約は作らない。
  - 判断対象：訂正・仕訳・報告版。
  - 根拠（`basis.inputs`）：定量的な要素（金額、比較の基準値、比率）と、質的な要因（利益への影響、不正・法令違反、関連当事者等）の一覧。
  - 結論：`Material | NotMaterial`。仕訳は作らない（outcome は `NoPosting`）。
  - 自動では判定しない。比率の計算は参考値として `Calculation` に残すだけにする。

### 4.3 訂正・取消・反対仕訳の扱い

| 手段 | Origin | 用途 |
| --- | --- | --- |
| 取消（反対仕訳） | `ReversalOf`（既存） | 記録そのものが不要だった |
| 訂正 | `CorrectionOf 元仕訳 理由`（新設。設計 6.8.5 の `Correct` を実装する） | 反対仕訳と正しい仕訳を同じ Tx で作る |
| 差額修正 | `AdjustmentOf 元仕訳 理由`（新設） | 反対仕訳を経由せず、差額だけを追加・減額する |

- 依頼にある「再計上」は訂正の後半、「追加計上」は差額修正の一種として扱う。別の種類にはしない。
- **締め済み期間（FR-COR-009）：**
  - 訂正・差額修正の会計日は Open な期間でなければならない（J5 はそのまま）。
  - 元の記録の会計日が締め済み期間にある場合は、「前期間の訂正（対象期間）」を導出して表示する。
  - 期間を再開してから当期内で直す経路も、現行どおり残す。

### 4.4 時間概念

| 時間 | 置き場所 | 状態 |
| --- | --- | --- |
| 経済的な効力発生 | 事実の `FactDates`（発生・契約・請求・決済・使用可能）、判断の `effectiveOn`、仕訳の会計日 | 既存 |
| 記録 | `TxHeader.recordedAt` と Tx の順序（順序の根拠は親子関係。DR-013） | 既存 |
| 認識（Known） | 事実の改訂と、判断（重要性・後発事象）の `knownOn` | 新設（3 か所に限る） |
| 判断 | 判断の `decidedOn` | 既存 |

### 4.5 Report Version の扱い

`FinalizedReport` を報告版として拡張する。新しい集約にはしない。

- **用途：** `ReportPurpose`（内部確定・財務諸表としての公表 等）を持たせる。税務申告書は、Tax コンテキストを実装するときに別の報告物として足す。
- **公表・提出の記録：** `ReportIssued { issuedOn, purpose, recipient, note }` のイベントを足す。承認は公表イベントの主体で表す（§3.4）。
- **版の関係：** 修正版は `Restates 元の報告 理由 [含めた訂正]` を持つ。
- **注記：** 注記を凍結内容に含め、digest の対象にする。

三つのビューは次のように区別する。

- **As-reported：** 凍結した報告版そのもの。再計算しない。
- **As-restated：** 元の報告と同じ仕様・範囲を、現在の Tx の状態で再計算した結果。このとき、`CorrectionOf` と `AdjustmentOf` の効果を元の記録の期間に帰属させる。訂正仕訳の会計日は当期なので、帰属先は元の記録の会計日で決める。
- **現在の方針を過去に当てるシミュレーション：** 作らない。方針の遡及適用は現行の PO2 で禁止している。必要になったら、修正再表示とは別の名前の機能にする。

### 4.6 因果関係・依存関係

- 関係を保存する専用のストアは作らない。各集約が持つ参照から導出する（設計 6.13 のとおり）。
- Query として次の 2 つを足す。
  - `TraceGraph`：上流（由来）と下流（派生）の探索。
  - `ImpactView`：事実・証憑・判断を起点に、影響を受ける判断（Stale）・仕訳・報告版・締めを列挙する。返すのは「影響がある」ことだけで、修正申告や再表示の要否は返さない。

### 4.7 財務会計と税務の境界

- 事実は共有し、判断と記録は観点ごとに持つ。
- 税務は Tax コンテキストが自分の集約として持ち、Ledger には書き込まない（設計 6.16、承認済み）。
- 今回は実装しない。

---

## 5. Phase 3：永続化（ご判断をお願いしたい）

### A（推奨）：JSON の Tx を正本にする

- 基本設計書 9 章のとおり実装する。
- SQLite は、性能評価で必要になった時点で `.owl/cache/` の索引として足す。

### B：SQLite を正本にする場合の最小構成

```sql
CREATE TABLE tx (
  seq INTEGER PRIMARY KEY,
  id TEXT NOT NULL UNIQUE,
  parent TEXT REFERENCES tx(id),
  book TEXT NOT NULL,
  actor TEXT NOT NULL,
  recorded_at TEXT NOT NULL,
  format INTEGER NOT NULL
);
CREATE TABLE event (
  tx_seq INTEGER NOT NULL REFERENCES tx(seq),
  n INTEGER NOT NULL,
  type TEXT NOT NULL,
  v INTEGER NOT NULL,
  payload TEXT NOT NULL,          -- JSON（設計 9.2 のイベントと同じ形）
  PRIMARY KEY (tx_seq, n)
);
CREATE TRIGGER tx_no_update BEFORE UPDATE ON tx BEGIN SELECT RAISE(ABORT, 'append-only'); END;
CREATE TRIGGER tx_no_delete BEFORE DELETE ON tx BEGIN SELECT RAISE(ABORT, 'append-only'); END;
-- event にも同じ 2 つのトリガーを付ける。
-- 読み取りモデル用のテーブル（projection_*）は、再生で作り直せるものだけを置く。
```

- 1 つのコマンドが、1 つの SQLite トランザクションであり、1 つの Tx になる。
- ドメインの型はテーブルを知らない。テーブルとの対応は Infrastructure の符号化だけが持つ。
- **B を選ぶと失うもの：**
  - Git による差分・統合・タグ。DEC-007・DEC-008 の機能を自前で作り直すことになる。
  - テキストとしての長期的な可読性。

---

## 6. Phase 4：段階的な実装計画

- 順序は依頼 Phase 4 の優先順位に合わせた。
- 各 Step を TDD で進める（RED を確認 → GREEN → REFACTOR）。既存の 726 件は壊さない。

| Step | 内容 | 主な変更箇所 | 新しいモジュール |
| --- | --- | --- | --- |
| 1 訂正履歴 | `CorrectionOf`・`AdjustmentOf`、変更理由の型、締め済み期間の訂正の表示 | JournalEntry、Journal.decide、Correction、Journal の Port と Command（Correct・Adjust） | `Shared/ChangeReason` |
| 2 事実と判断 | `RevisionKind`・`knownOn`、`Modifies`、判断の改訂理由 | Fact、Decision、Fact と Decision の Port | なし |
| 3 判断根拠 | 重要性判断、`DecisionExplanation`（判断の Tx 時点の状態で答える） | Decision、Query | `Query/DecisionExplanation` |
| 4 過去時点 | 記録軸（Tx・記録日時）と会計日軸による照会、`(TxHeader, イベント)` 列を入力とする射影の基盤 | Query | `Query/History` |
| 5 報告版 | `ReportIssued`・注記・`Restates`、As-restated の計算 | Reporting、Book | `Query/RestatedView` |
| 6 因果追跡 | `TraceGraph`、`ImpactView` | Query | 2 モジュール |
| 7 永続化 | §5 の決定に従う | Infrastructure | — |

**影響範囲**
- 既存のイベント型にフィールドを足すため、構成子を直接使うテストと Port に修正が及ぶ。
- 永続化をまだ実装していないので、保存済みデータの移行（アップキャスタ）は要らない。変更するなら、今が最も安い。
- 状態（`BookState`）は、イベントがどの Tx で起きたかを保持しない。設計 4.3 規則 4 にある「Tx ヘッダを記録に刻む」処理が未実装のためである。Step 4 では、射影の入力を Tx ヘッダ付きのイベント列にして補う。

**文書の更新**
- 各 Step で基本設計書の該当節を更新する。
- 変更理由の分類・重要性判断・報告版の公表は要件の追加になるので、REQ-CHG-004 として要件定義書 31.1 に記録することを提案する。

---

## 7. テストケース A〜J の対応

| ケース | 現状 | 計画 |
| --- | --- | --- |
| A 通常の取引 | 実装済み（RecordTransaction、LinkEvidence ほか） | なし |
| B 事実の誤登録 | 改訂として追跡できる。誤りか新しい情報かは区別しない | Step 2 |
| C 契約変更 | 別の事実と `RelatedTo` の関係で表せる。「変更」という意味は区別しない | Step 2（`Modifies`） |
| D 会計判断の変更 | 実装済み（`SupersedeDecision`。事実は変わらない） | Step 2 で理由を分類 |
| E 見積りの変更 | 減価償却は実装済み（`ReviseEstimate`、AS5）。貸倒引当金は機能自体が対象外 | なし |
| F 過年度誤謬 | 反対仕訳だけ。当初の報告と修正後の報告を区別しない | Step 1・5 |
| G 重要性判断 | なし | Step 3 |
| H 税務との差異 | なし（P2） | 延期を提案 |
| I 過去時点の再現 | 再生の関数だけ。照会はない | Step 4・5 |
| J 影響範囲の追跡 | 事実 → 判断の Stale だけ | Step 6 |

---

## 8. 承認をお願いしたい事項

1. **永続化：** A（JSON の Tx が正本。SQLite は必要時の索引）か、B（SQLite が正本。要件変更が必要）か。
2. **変更理由：** 5 種に絞り、過年度か・報告済みかは導出すること（§3.3）。
3. **新しい集約を作らないこと：** 重要性判断は Decision、報告版は FinalizedReport の拡張で実現する（§4.2、§4.5）。
4. **承認者：** フィールドを足さず、提案・確定・公表の各 Tx の主体で表すこと（§3.4）。
5. **認識時点：** 事実の改訂・後発事象・過年度誤謬の判断の 3 か所に限ること（§3.5）。
6. **延期するもの：** ケース H（税務）と後発事象（§3.6、§4.1）。
7. **進め方：** Step 1〜6 の順序で進めること（§6）。
