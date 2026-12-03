# OWL 会計差分管理 改修設計（実装前の成果物）

| 項目 | 内容 |
| --- | --- |
| 作成日 | 2026-12-03 |
| 入力 | [Phase 1 レビュー](accounting-change-review.md)と、それに対する回答・改修方針 |
| 状態 | 承認待ち。本書の作成にあたりコードは変更していない |
| 構成 | 回答 §12 の成果物 1〜8 に対応して §1〜§8 を置く。§9 に承認をお願いしたい事項をまとめる |

---

## 0. 回答の反映先

| 回答の指示 | 反映先 |
| --- | --- |
| 永続化は A。保存・排他・親子関係・分岐・統合・競合・復旧・版をプロトコルとして明文化する | §6 |
| 変更分類を単一の列挙型にせず、軸を分ける。分類と処理の選択を分ける | §2 |
| 過年度誤謬を、記録からの導出だけでなく評価の判断として設ける | §1.3、§2.3 |
| 改訂の 2 分類で会計処理を自動決定しない | §2.4（規則 C6） |
| 訂正 3 方式の不変条件。部分訂正・複数回の差額修正・二重訂正・再訂正 | §3.3 |
| 再開による訂正と当期の訂正を区別する | §3.3（K11） |
| 重要性判断を Decision の NoPosting に押し込めない | §1.3 |
| 5 つの時間概念。As-known-at の定義 | §1.4、§5.5 |
| Finalized・Approved・Issued を区別する。凍結する項目 | §4 |
| As-reported・Restated・Retrospectively applied・Reclassified を区別する。機械的に期間へ帰属させない | §5 |
| PO2 を、仕訳の不変性と報告上の遡及処理に分けて再検討する | §5.6 |
| 双方向の追跡と ImpactView | §7（Step 6）、§8 |
| 税務は延期。後発事象は日付の関係を保持する | §1.4、§5.5 |
| 改修順序 0〜7 | §7 |

---

## 1. 修正後のドメインモデル

### 1.1 全体像

`[新]` は追加、`[変]` は変更を表す。

```
 Evidence ◄── EvidenceLink / Waiver ── 事実・判断・評価[新]・仕訳・報告版
 Ingestion: Observation ──Identifies──► BusinessEvent（経済的事実）
                                          knownOn[新]
                                          revisions：kind[新]・knownOn[新]・reason
                                          FactLink：Settles / Returns / Refunds / RelatedTo / Modifies[新]
 Policy: PolicyVersion（transition[新]：Prospective | Retrospective）
            │
            ▼
 Assessment[新]（評価判断）
   ErrorAssessment：誤謬か、過年度誤謬か
   MaterialityAssessment：重要性
            │ ErrorCorrection が参照する
            ▼
 AccountingDecision
   change[新]：会計上の変更区分
   periodEffects[新]：遡及処理の期間別影響額
   JournalTarget.amends[新]：訂正の方式と対象仕訳
            │
            ▼
 JournalEntry
   origin：FromDecisions / Manual / ReversalOf / OpeningBalance
           CorrectionOf[新] / AdjustmentOf[新]
   kind：Regular / Opening / ClosingAdjustment[変：旧 Adjustment] / Reversal
            │ 確定明細
            ▼
 FinalizedReport（報告版）
   notes[新]・title[新]・lineage[新]
   approval[新]・issuances[新]
```

### 1.2 概念と責務

| 概念 | 答える問い | 集約 | 変更 |
| --- | --- | --- | --- |
| 経済的事実 | 何が起きたか。いつ知ったか | BusinessEvent | 知った日、改訂の種類、`Modifies` の関係 |
| 評価判断 | 誤謬か。重要か | Assessment | 新設 |
| 会計判断 | どう認識・分類・測定するか。どんな会計上の変更か | AccountingDecision | 変更区分、期間別影響額、訂正の方式 |
| 会計記録 | 帳簿に何を記録したか。何を直したか | JournalEntry | 訂正・差額修正の由来 |
| 報告版 | 何を確定し、承認し、誰に出したか | FinalizedReport | 注記・系譜・承認・交付 |

### 1.3 評価判断（Assessment）を独立させる理由と構造

重要性判断と誤謬の評価は、AccountingDecision に載せると不自然である。

- **Decision の不変条件が当てはまらない：**
  - 処理区分が方針で対応済みか（D5）
  - 結果が仕訳になるか、ならないか（Outcome）
  - 仕訳を生成できるか（D7）
  - 判断時点の事実の版（basedOn）
- **評価判断に要るものが Decision にない：**
  - 判断対象は会計記録や他の評価であり、事実とは限らない。
  - 結論の型が異なる。
  - 定量・定性の要素を持つ。

一方、ライフサイクルは同じである（提案 → 確定 → 改訂・取下げ）。そこで、新しいコンテキスト **Assessment** に一つの集約を置き、内容を和型で持つ。

```haskell
data Assessment = Assessment            -- 集約ルート。構成子は非公開
    { assessmentKey :: AssessmentId
    , content :: AssessmentContent
    , reason :: Reason
    , standards :: [StandardRef]        -- 適用した基準（IAS 8、IAS 1 等）
    , policy :: Maybe PolicyRef         -- 判断日に適用される方針（自動設定）
    , assessedBy :: Actor               -- 判断者。確定者は確定 Tx の主体
    , decidedOn :: Day                  -- 判断日（Decided Time）
    , status :: AssessmentStatus        -- Proposed | Confirmed | Superseded AssessmentId Reason | Withdrawn Reason
    }

data AssessmentContent
    = ErrorContent ErrorAssessment
    | MaterialityContent MaterialityAssessment
```

#### 誤謬の評価（ErrorAssessment）

```haskell
data ErrorAssessment = ErrorAssessment
    { errorSubjects :: NonEmpty EntityRef        -- 誤りと考える記録（仕訳・判断・事実）
    , errorKnownOn :: Day                        -- 組織が誤りを知った日（Known Time）
    , affectedPeriods :: [AffectedPeriod]        -- 判断時点に導出し、凍結する（basedOn と同じ考え方）
    , informationExisted :: Answer               -- 当時、その情報は存在したか
    , reasonablyObtainable :: Answer             -- 当時、合理的に入手し考慮できたか
    , originalJudgementReasonable :: Answer      -- 当時の判断は、当時の情報に照らして合理的だったか
    , errorConclusion :: ErrorConclusion
    }

data Answer = Yes Text | No Text | Undetermined Text    -- 回答と、その説明
data ErrorConclusion = PriorPeriodError | CurrentPeriodError | NotAnError

data AffectedPeriod = AffectedPeriod
    { affectedPeriod :: PeriodId
    , closedBy :: Maybe CloseId                  -- 判断時点で有効な締め
    , reportedIn :: [(ReportId, ReportStage)]    -- 判断時点の報告版と段階（Finalized / Approved / Issued）
    }
```

- **導出する部分：** 影響期間、締めの状態、報告版の段階。対象の記録の会計日・適用日から、判断の時点で導出する。
- **判断する部分：** 入手可能性・合理性の 3 つの問いへの回答と、結論。
- 結論の整合性は §2.3 の規則で検証するが、結論そのものは自動では決めない。

#### 重要性判断（MaterialityAssessment）

```haskell
data MaterialityAssessment = MaterialityAssessment
    { materialityTargets :: NonEmpty AssessmentId   -- 判断対象の誤謬（確定した ErrorAssessment）
    , consideredWith :: [AssessmentId]              -- 集約して評価した、他の未訂正の誤謬
    , quantitative :: [QuantitativeMeasure]
    , qualitative :: [QualitativeFactor]
    , materialityConclusion :: Materiality          -- Material | NotMaterial（判断者が決める）
    }

data QuantitativeMeasure = QuantitativeMeasure
    { measureName :: Text                 -- 例：「当期純利益への影響」
    , misstatement :: Money               -- 誤謬の金額（対象と集約対象の合計を含む）
    , benchmarkName :: Text               -- 例：「当期純利益」
    , benchmark :: Money
    , ratio :: Maybe Rational             -- ドメインが計算する参考値。基準額が 0 なら Nothing
    }

data QualitativeFactor = QualitativeFactor { factor :: FactorKind, present :: Bool, note :: Text }

data FactorKind
    = TurnsProfitIntoLoss | ChangesTrend | Fraud | LegalViolation | RelatedParty
    | EarningsManagement | AffectsUsersDecisions | OtherFactor Text
```

- 比率は計算して記録するが、結論の入力は必須で、計算結果から推定しない。
- 定性の要素は、確認した項目を `present = False` でも残す。これで「検討したが該当しなかった」ことが分かる。

### 1.4 時間概念

すべての記録にすべての時刻を持たせることはしない。知った日と記録した日がずれ得る記録にだけ、Known Time を置く。

| 時間 | 意味 | 置き場所 |
| --- | --- | --- |
| Effective Time | 経済的な効力・会計上の適用の日 | 事実の `FactDates`、判断の `effectiveOn`、仕訳の会計日、期間別影響額の年度 |
| Known Time | 組織がその情報を知った日 | 事実の `knownOn`[新]、改訂の `knownOn`[新]、取消の `knownOn`[新]、誤謬の評価の `errorKnownOn`[新] |
| Recorded Time | OWL に記録した日時と順序 | `TxHeader.recordedAt` と Tx の親子関係（既存） |
| Decided Time | 判断した日 | 判断・評価判断の `decidedOn`（既存・新） |
| Issued Time | 承認・公表・提出・交付の日 | 報告版の `approvedOn`[新] と、交付ごとの `issuedOn`[新] |

- `knownOn` は省略できる。省略した場合は、記録 Tx の記録日（帳簿の時間帯で日付にした値）とし、利用者が申告した値と区別できるように「省略」も記録する。
- `knownOn` は記録日より後の日付にできない（まだ知らない情報は記録できない）。

---

## 2. 変更分類の型設計

### 2.1 軸を分ける

| 軸 | 問い | 型 | 置き場所 | 決め方 |
| --- | --- | --- | --- | --- |
| ① 情報の変化 | 記録した事実の情報の何が変わったか | `RevisionKind = CorrectsRecord \| AddsInformation` | 事実の改訂 | 利用者の入力 |
| ② 会計上の変更区分 | 会計上、どの種類の変更か | `ChangeCategory`（§2.2） | 会計判断の `change` | 利用者の入力と、整合性の検証 |
| ③ 誤謬の評価 | 誤謬か。過年度誤謬か | `ErrorConclusion` | 評価判断 | 3 つの問いへの回答と結論。整合性の検証 |
| ④ 処理の方法 | 記録・報告をどう直すか | 仕訳の Origin（`ReversalOf` / `CorrectionOf` / `AdjustmentOf`）、判断の Supersede、報告版の lineage | 記録の構造 | 利用者の選択 |
| ⑤ 期間・報告上の状態 | 影響する期間はどんな状態か | `AffectedPeriod`、報告版の段階 | 導出（誤謬の評価では凍結） | 導出のみ |

### 2.2 会計上の変更区分

```haskell
-- Owl.Domain.Shared.Change
data ChangeCategory
    = PolicyChange PolicyRef                   -- 会計方針の変更（新しい版）
    | EstimateChange                           -- 会計上の見積りの変更
    | PresentationChange                       -- 表示方法の変更（分類・表示区分）
    | ErrorCorrection (NonEmpty AssessmentId)  -- 誤謬の訂正。確定した誤謬の評価を参照する
    | NotAnAccountingChange                    -- 会計上の変更にも誤謬にも当たらない更新（概算額から確定額へ 等）
```

### 2.3 回答で挙げられた用語の置き場所

| 用語 | 表すもの | 置き場所 |
| --- | --- | --- |
| Error Correction | 会計上の変更区分 | ② `ErrorCorrection`（③ の評価を参照） |
| New Information | 情報の変化 | ① `AddsInformation`。判断の側は、その結果として ② の `EstimateChange` か `NotAnAccountingChange` になる |
| Accounting Policy Change | 会計上の変更区分 | ② `PolicyChange` |
| Change in Accounting Estimate | 会計上の変更区分 | ② `EstimateChange` |
| Presentation Change | 会計上の変更区分 | ② `PresentationChange`。報告版の `Reclassifies`（§5） |
| Prior Period Error | 評価の結論 | ③ `PriorPeriodError`。⑤ の導出を前提とし、判断で確定する |
| Reversal | 処理の方法 | ④ `ReversalOf` |
| Correction | 処理の方法 | ④ `CorrectionOf` |
| Adjustment | 処理の方法 | ④ `AdjustmentOf` |

### 2.4 整合性の規則

decide で検証する。いずれも「矛盾を拒否する」規則であり、分類から処理を自動では選ばない。

| ID | 規則 |
| --- | --- |
| C1 | `SupersedeDecision` には `change` が必須 |
| C2 | 訂正・差額修正（`amends`）を伴う判断には `change` が必須 |
| C3 | `ErrorCorrection` が参照する評価は、存在し、確定済みで、誤謬の評価であり、結論が `NotAnError` でないこと |
| C4 | `PolicyChange v` の v は、新しい判断に適用される方針の版と一致すること |
| C5 | `EstimateChange` で改訂する旧判断は、種類が Estimate または Measurement であること |
| C6 | 事実の改訂の種類（①）から ② を推定しない。改訂で要再判断（Stale）になった判断の改訂でも、② は利用者が選ぶ |
| E1 | `informationExisted = No` なら、結論は `NotAnError` でなければならない（当時存在しなかった情報で誤謬にはならない） |
| E2 | `PriorPeriodError` には、影響期間の少なくとも一つが Approved 以上の報告版の対象であることを要する |
| E3 | `CurrentPeriodError` は、影響期間に Approved 以上の報告版がない場合に限る |
| E4 | 3 つの問いへの回答は必須。`Undetermined` は説明付きで許す |
| M1 | 重要性判断の対象と集約対象は、確定した誤謬の評価で、結論が `NotAnError` でないこと |
| M2 | 重要性の結論は入力必須。比率は参考値としてだけ計算する |

E2・E3 の「報告済み」の境目は Approved とした。IAS 8 は「公表の承認」を基準にしており、承認の記録が §4 で初めてできるためである。

---

## 3. 状態遷移

### 3.1 経済的事実

```
 (なし) ─RecordFact AsDraft─► Draft ─EditDraftFact─► Draft
 Draft ─DiscardDraftFact─► (破棄)
 Draft ─ConfirmFact─► Confirmed
 (なし) ─RecordFact AsConfirmed─► Confirmed
 Confirmed ─ReviseFact(kind, knownOn, reason)─► Confirmed（版 n+1）
 Confirmed ─RetractFact(knownOn, reason)─► Retracted
```

- 契約変更は改訂ではなく、新しい事実として記録し、`LinkFacts Modifies 新 元` で関係付ける。
  - 自己参照と循環（`Settles` と同じ到達判定）を禁止する。
  - 同じ組の重複も禁止する。
- `RetractFact` は「実在しなかった」ことを表すので、種類を持たない（常に記録の誤り）。

### 3.2 会計判断と評価判断

```
 Proposed ─Confirm─► Confirmed ─Supersede(new, change)─► Superseded(new)
 Proposed ─Withdraw─► Withdrawn
```

- 評価判断も同じ遷移を持つ。改訂には理由が必須（変更区分は持たない）。
- 確定した誤謬の評価を改訂すると、それを参照する確定判断と重要性判断は要再判断として導出する（`staleDecisions` を拡張する）。

### 3.3 仕訳

```
 Draft ─edit─► Draft    Draft ─discard─► (破棄)    Draft ─post─► Posted(Active)

 Posted(Active) ─Reverse─────────► Reversed（R：反対仕訳、ReversalOf）
 Posted(Active) ─Correct──────────► Corrected（R1..：グループ全体の反対仕訳 ＋ N：CorrectionOf、Active）
 Posted(Active) ─Adjust───────────► Active のまま（A：AdjustmentOf、Active。複数可）
```

**訂正グループ：** 元仕訳と、それを対象とする有効な差額修正をまとめたもの。訂正（Correct）はグループ全体を取り消す。

状態の保存は最小限にする。

- 既存の `reversedBy` を、訂正で取り消された仕訳にも使う。
- 「訂正済み」かどうかは、N の `CorrectionOf` から導出する。
- 差額修正の一覧は、`AdjustmentOf` から導出する。

**不変条件**（既存の J1〜J12 に加える）

| ID | 不変条件 |
| --- | --- |
| K1 | 訂正・差額修正の対象は、確定済みで取り消されていないこと。種類が Reversal でなく、由来が `AdjustmentOf` でないこと（グループの根を指す） |
| K2 | 訂正は一つの Tx で行う。根と有効な差額修正をすべて反転した反対仕訳と、新しい仕訳 N を作り、すべて転記する |
| K3 | 訂正済み（取り消された）仕訳を再訂正することはできない（`AlreadyReversed`）。訂正後の N は通常の仕訳として再訂正できる（訂正の連鎖） |
| K4 | 有効な差額修正を持つ仕訳は、単独で取り消せない（`HasActiveAdjustments`）。差額修正を先に取り消すか、訂正（K2）を使う |
| K5 | 差額修正は、それ自体で J1〜J5 を満たす（貸借一致・明細の正値・有効な科目・Open な期間）。同じ根に何回でも行える |
| K6 | 差額修正を差額修正の対象にはできない。根を対象にする |
| K7 | 訂正・差額修正の会計日は、元仕訳の会計日以降で、Open な期間内にあること |
| K8 | 訂正で、N がグループの正味の効果と同じなら拒否する（`NoEffectiveChange`） |
| K9 | 取り消す仕訳（根・差額修正）に有効な消込があれば、J10 を適用する。消込の取消を明示した場合（既存の `ReverseWithClearings` を訂正に拡張）だけ許す |
| K10 | 訂正・差額修正は、判断（`change` 付き）から生成する。手動の反対仕訳（`ReverseJournal`）は従来どおり理由だけで行える |
| K11 | 締め済み期間の記録の訂正は、次の 2 つを導出で区別して表示する。記録の構造は同じである |

K11 の 2 つの区別：

- **当期訂正：** 元仕訳の期間が締め済みのまま、後の Open な期間に訂正を記録した。「前期間（対象期間）の訂正」と表示する。
- **再開訂正：** 元仕訳の期間を再開し（`Reopened` の締めがある）、その期間内に訂正を記録した。「締め（CLS-…）を再開して訂正」と表示し、再開理由を添える。

**多明細の部分訂正：** 一部の明細だけを直す場合は、次のどちらかを使う。

- 訂正：変わらない明細も含めて、正しい全明細を N に書く。
- 差額修正：差額だけを書く。

明細単位で取り消す操作は作らない。部分的な反転は、借方合計と貸方合計の一致（J1）が成り立たない中間状態を生むためである。

**性質：** 訂正グループの記録をすべて合計した正味の効果は、次と一致する。

- 訂正前：根 ＋ 有効な差額修正
- 訂正後：N

### 3.4 名前の整理

既存の `EntryKind.Adjustment`（決算整理。償却・処分で使用）を `ClosingAdjustment` に改める。新設する差額修正 `AdjustmentOf` との取り違えを防ぐためである。

---

## 4. 報告版（Report Version）のライフサイクル

```
 FinalizeReport・締め・Restate・ApplyRetrospectively・Reclassify
        │
        ▼
    Finalized ──ApproveReport──► Approved ──IssueReport──► Approved（交付 1 回目＝Issued）
                                                        └─IssueReport──► 交付 2 回目以降（提出先ごと）
    Finalized / Approved（未交付）◄── 新しい版の Replaces が指す ＝ 置き換え済み（導出）
```

**イベント**

```haskell
ReportFinalized FinalizedReport                -- 既存を拡張（注記・表題・系譜）
ReportApproved ReportId Day                    -- 承認日。承認者は Tx の主体
ReportIssued ReportId Issuance

data Issuance = Issuance
    { issuedOn :: Day
    , channel :: IssueChannel                  -- Publication | Submission | Delivery
    , recipient :: Text                        -- 公表先・提出先・交付先
    , externalRef :: Maybe Text                -- 受付番号など、報告物の外部での識別
    , issueNote :: Maybe Text
    }

data ReportLineage
    = Original
    | Replaces ReportId Reason                                 -- 未交付の版の差し替え
    | Restates ReportId (NonEmpty DecisionId)                  -- 修正再表示
    | RetrospectivelyApplies ReportId PolicyRef (NonEmpty DecisionId)
    | Reclassifies ReportId Reason                             -- 表示方法の変更による組替え
```

**不変条件**

| ID | 不変条件 |
| --- | --- |
| RV1 | Finalized 以降、内容（数値・注記・表題・仕様・基準 Tx・系譜・digest）は変更できない |
| RV2 | 承認できるのは、未承認の Finalized の版だけ。承認日は報告の対象期間の末日以降 |
| RV3 | 交付できるのは、承認済みの版だけ。交付日は承認日以降。交付は何回でも記録できる |
| RV4 | `Replaces` が指せるのは、未交付の版だけ。交付済みの版は、修正再表示・遡及適用・組替えの対象になる |
| RV5 | `Restates` / `RetrospectivelyApplies` / `Reclassifies` が指せるのは、交付済みの版だけ（As-reported を基礎にする） |
| RV6 | 締めで作る報告は Finalized で止まる。承認・交付は任意 |
| RV7 | 同じ仕様・同じ基準 Tx・同じ系譜の確定は一つ（既存の重複防止を拡張する） |

**報告版に凍結する項目**（回答 §8 の一覧との対応）

| 項目 | 保持の場所 |
| --- | --- |
| 対象期間 | `spec.range`（既存） |
| 報告物の種類 | `spec.kind`（既存）と表題[新] |
| 適用基準・方針 | `Statement.policies`・`limitations`（既存） |
| 基準 Tx | `spec.at`（既存） |
| 報告数値 | `figures`（寄与明細付き、既存） |
| 注記 | `notes`[新] |
| 使用した仕様・計算の版 | `spec.specificationVersion`（既存） |
| digest | 数値・注記・表題・系譜を対象にする[変] |
| 承認・公表・提出の日時 | `approvedOn`・`issuances`[新]。各 Tx の記録日時 |
| 報告物の識別情報 | 報告版の ID、表題[新]、交付ごとの `externalRef`[新] |
| 元の報告との関係 | `lineage`[新] |

---

## 5. As-reported・Restated・Retrospectively applied・Reclassified の定義

### 5.1 共通の原則

- どのビューも、元の報告版を上書きしない。修正後の報告は、それぞれ**新しい報告版**として確定し、承認・交付の対象になる。
- 修正後の数値は、「凍結した As-reported の数値」と「確定した会計判断が明示した期間別影響額」から計算する。
- 現在の台帳を再計算して、訂正仕訳を会計日から元の期間へ機械的に帰属させることはしない。
- 台帳（確定仕訳）は変わらない。

### 5.2 期間別影響額（PeriodEffect）

遡及的な処理の金額は、判断に明示する。

```haskell
data PeriodEffect = PeriodEffect
    { effectYear :: FiscalYearId          -- 影響を帰属させる年度
    , effectAccount :: AccountId
    , effectAmount :: Money               -- その年度内の増減。借方を正とする
    , effectCalculation :: Maybe Calculation
    }

-- DecisionInput に追加
inputPeriodEffects :: [PeriodEffect]
inputImpracticable :: Maybe (FiscalYearId, Reason)   -- これより前の年度は実務上算定できない
```

**当期の仕訳**

- 過年度の影響を当期の台帳に反映する仕訳は、判断の明細として利用者が選ぶ。
- 典型的には、資本の科目「過年度修正（期首利益剰余金の修正）」と、影響を受ける資産・負債の科目に計上する。
- 標準科目表に、この資本の科目を追加する。

**整合性の規則**

| ID | 規則 |
| --- | --- |
| RS1 | 年度ごとに、期間別影響額の借方と貸方が一致する |
| RS2 | 資産・負債の科目ごとに、過年度の影響額の累計が、当期の仕訳の同じ科目への影響と一致する |
| RS3 | 実務上算定できない年度を宣言した場合、それより前の年度の影響額を持てない。累積的な影響は、宣言した年度の期首に帰属させる |

RS1 と RS2 が成り立てば、損益の影響の累計は資本の修正額と一致する。

### 5.3 4 つのビュー

| ビュー | 定義 | 前提 | 計算 |
| --- | --- | --- | --- |
| As-reported | 実際に公表・提出・交付した内容 | 交付済みの報告版 | 凍結した数値をそのまま示す。再計算しない（再現の確認は既存の `verifyReport`） |
| Restated | 過年度誤謬の修正再表示 | 確定した判断が、`ErrorCorrection` で `PriorPeriodError` の評価を参照し、その評価を対象とする確定した重要性判断がある（結論は問わない）。実施するかどうかは利用者が選ぶ | As-reported の数値に、判断の期間別影響額のうち対象範囲に属するものを加え、As-reported の科目の木で集計し直す |
| Retrospectively applied | 会計方針の遡及適用 | 方針の版の `transition = Retrospective`。判断が `PolicyChange v` | Restated と同じ計算。根拠は方針変更の判断 |
| Reclassified | 表示方法の変更による組替え | 理由。判断（`PresentationChange`）を任意で添える | 凍結した寄与明細と金額をそのまま使い、別の時点の科目体系の木で集計し直す。金額の合計は変わらない |

**範囲の扱い**

- 貸借対照表（ある日時点）：その日が属する年度以前の影響額の累計を加える。
- 損益計算書（期間）：その期間の年度の影響額を加える。

**寄与の示し方**

- 修正後の報告版の各表示行には、元の寄与明細に加えて「期間別影響額（DEC-…）」を寄与として示す。
- これにより、修正後の数値も由来をたどれる。

### 5.4 重要性と処理の関係

- 重要性の結論から、処理を自動では決めない。
- 重要でない過年度誤謬は、当期の訂正だけで済ませてもよい。重要な過年度誤謬でも、修正再表示の報告版を作るかどうかは利用者が選ぶ。
- 状態表示（StatusView）では、次の組合せを Warning とする。
  - 重要と判断した過年度誤謬について、修正再表示の報告版がない。
  - 過年度誤謬の評価があるのに、重要性判断がない。

### 5.5 As-known-at の定義

二つを別の照会として定義し、名前を分ける。

| 照会 | 意味 | 計算 | 厳密さ |
| --- | --- | --- | --- |
| `asRecordedAt`（Tx または日時） | その時点で OWL に記録されていた内容 | Tx 列の前方部分を再生する | 厳密に再現できる |
| `knowledgeAt`（日付） | その日に組織が知っていたと記録された事実・評価 | 事実・改訂・取消・誤謬の評価のうち、Known Time がその日以前のもの。後から記録したものも含む | 利用者の申告に基づく。申告であることと、省略して既定値を使ったものを結果に明示する |

**後発事象の扱い：** 分類の判断は延期する。日付の関係だけを照会で示す（`SubsequentEventView`）。

- 対象は、貸借対照表を含む報告版ごとに、事実の発生日または Known Time が「決算日の翌日から承認日まで」の範囲に入るもの。
- 承認日（§4）と事実の Known Time（§1.4）を保持すれば導出できる。

### 5.6 PO2 の再検討

| 区別 | 扱い |
| --- | --- |
| 台帳上の方針の適用開始日 | PO2 を維持する。新しい方針の版の `effectiveFrom` は、最後に締めた期間より後でなければならない。過去の判断・確定仕訳を新しい方針で作り直さない |
| 報告上の遡及処理 | 方針の版の `transition` と、判断の期間別影響額で表す。確定仕訳を変えずに、遡及適用した報告版（Retrospectively applied）を作れる |

つまり PO2 は「確定記録の不変性」の規則として残す。「遡及適用ができない」という制約は、報告版の層で解消する。

---

## 6. JSON Tx の保存・再生・Git 統合プロトコル

基本設計書 9 章を具体化し、未決だった点を決める。

### 6.1 Tx の形式

```json
{
  "format": 1,
  "book": "<帳簿 ID>",
  "tx": "<Tx ID（UUIDv7）>",
  "link": { "follows": "<親 Tx ID>" },
  "recordedAt": "2027-02-28T01:15:00Z",
  "actor": { "tag": "User", "contents": "owner" },
  "events": [ { "tag": "JournalEvent", "contents": { "tag": "JournalPosted", "contents": "<仕訳 ID>" }, "v": 1 } ]
}
```

**実装での決定（Step 0）：**
- `depth`（表示用の深さ）と `command`（コマンドの要約）は持たない。順序の根拠ではなく、表示の必要が生じたときに足す（足すときは形式の版を上げずに読める任意のフィールドにする）。
- 構成子の形は `Owl.Infrastructure.Codec` だけが決める。ドメインの型は `Generic` を導出するだけで aeson に依存しない。
  - 引数のない構成子は文字列、レコードは `{"tag", フィールド…}`、位置引数は `{"tag", "contents"}`。
  - 型名と同じ名前の構成子が値を一つだけ包む型（`PeriodId` 等）は、包んだ値そのもの。
  - スマートコンストラクタを持つ値オブジェクト（`Positive`・`Reason`・`ContentHash`・`DateRange`・`PolicyId`）は、復号でも同じ検証を通す。

**親子関係（`link`）は 3 種類**

| 種類 | 形 | 用途 |
| --- | --- | --- |
| 最初の Tx | `{"genesis": true}` | 帳簿作成 |
| 通常の Tx | `{"follows": 親}` | 親はちょうど一つ |
| 統合 Tx | `{"merges": [親1, 親2, …], "order": [Tx…]}` | 親が 2 つ以上。`order` は分岐点より後のすべての Tx を確定した順に並べたもの。イベントは持たない |

ドメインの型は次のとおり。

```haskell
data TxLink = Genesis | Follows (Id 'KTx) | Merges (NonEmpty (Id 'KTx)) [Id 'KTx]
-- TxHeader.txParent :: Maybe (Id 'KTx) を txLink :: TxLink に置き換える
```

- `depth` は親からの深さ（統合 Tx は親の最大値 + 1）。表示用で、一意ではない。順序の根拠は `link` だけとする（DR-013）。
- ファイル名は `tx/<記録年>/<記録月>/<Tx ID>.json` とする。設計書 9.2 の連番は分岐で衝突するので、ファイル名に入れない。
- JSON はキーを辞書順に並べ、整形して書く（決定性）。金額は整数、日付は `YYYY-MM-DD`、日時は UTC の ISO 8601。

### 6.2 書込（原子性と排他）

```
1. .owl/lock/ を作成する（ディレクトリの作成は原子的）。既にあれば E-STO-001 Locked
   （保持者の owner.json：プロセス ID・利用者・端末・取得日時を表示する）
2. 末端 Tx の集合を読み直し、判断に使った状態の末端と一致することを確かめる
   （不一致なら E-STO-002 Stale。Application は再読込して判断をやり直す。自動の再試行は 1 回）
3. 証憑があれば evidence/ に一時名で書き、ディスクへ同期してから名前を変える（Tx より先）
4. Tx を .owl/tmp/<Tx ID>.json に書き、ディスクへ同期する
5. tx/<年>/<月>/<Tx ID>.json へ名前を変える（同じボリューム内。Windows では置換付きの移動）
6. ロックを解除する（bracket で必ず実行）
```

**実装での決定（Step 0）：**
- 同じ Tx のファイルが既にあれば上書きせず拒否する（`AlreadyStored`。保存の再試行で記録を失わない）。
- 分岐したままの帳簿への通常の書込は、期待した末端と実際の末端が一致しないので `Stale` として拒否される（E-STO-004 を兼ねる）。
- ロックの保持者の情報（owner.json）と `owl unlock --force` は CLI と一緒に足す。
- POSIX でのディレクトリ自体の同期（名前の変更の永続化）は省略している。電源断への耐性が必要になったら足す。
- 末端の検査は保存のたびにすべての Tx を読む（Tx の数に比例）。遅くなったら末端の索引を持つ。

ディスクへの同期は、POSIX では `fsync`、Windows では `FlushFileBuffers` を使う。Haskell の標準ライブラリにはないので、`unix` と `Win32` を OS ごとに条件付きで使う（§6.8）。

### 6.3 読込と再生

```
1. tx/ 以下を列挙して復号する（形式の版を確認し、旧い版は変換する。§6.7）
2. 検査：帳簿 ID の一致、Tx ID の重複、親の欠落、親子関係の循環
3. 線形化（純粋関数 linearize）
   - 末端が一つで分岐がない → 親をたどった順
   - 統合 Tx がある → その order に従う
   - 分岐があり統合 Tx がない → Diverged
     照会用に「分岐の最初の Tx の UUID 順」で各系列を並べる（表示のためだけ）。更新は拒否する（E-STO-004）
4. 再生：replayTransaction（親がすべて適用済みであることだけを確かめる）で順に適用し、帳簿全体を検証する（第 7 章）
```

`applyTransaction`（親 = 現在の末端を要求する。コマンドの記録用）とは別に、履歴の再生用の `replayTransaction` を Domain に置く。

### 6.4 Tx の親子関係と Git のコミット DAG

| 観点 | Tx の親子関係 | Git のコミット |
| --- | --- | --- |
| 意味 | 会計イベントを適用する因果順序 | 保存の履歴（ある時点の Tx ファイルの集合） |
| 親の数 | 通常 1、統合 Tx は 2 以上 | 通常 1、merge commit は 2 以上 |
| 順序の根拠 | 再生の順序はこれだけで決まる | 順序には使わない |

- **二つの DAG は対応させない。** 一つのコミットに Tx がいくつ含まれてもよく、コミットされていない Tx も会計上有効である（設計 9.7）。
- **Git の merge commit を作っても、Tx の統合にはならない。**
  - Git の統合で Tx ファイルの和集合ができ、分岐した Tx 列（同じ親を持つ Tx が 2 つ）が生じる。
  - OWL が統合を検証して統合 Tx を追記したときに、初めて会計上の統合になる。
  - merge commit の 2 つの親と、統合 Tx の 2 つの親は、別のものを指す（前者はコミット、後者は各系列の末端 Tx）。
- **rebase・cherry-pick：** Tx ファイルは中身を変えずに複製されるので、親子関係は保たれる。
- **Git での削除・巻き戻し：** 会計上の取消とはみなさない。
  - 途中の Tx の消失は、子の親が欠落することで読込時に検出する。
  - 末端の消失は、Git の HEAD のツリーとの比較で検出する（CHK-INT-04）。

### 6.5 統合の意味的な検証と競合

統合 Tx を追記できるのは、次の競合が一つもない場合だけである。

| ID | 競合 | 判定 |
| --- | --- | --- |
| MG1 | 同じ記録を両方の系列が変更または参照した（同じ事実・判断・仕訳・評価・消込・照合・資源 等。勘定科目を除く） | 純粋関数 `touchedRecords :: DomainEvent -> Set UUID`（イベントが言及するすべての識別子。`Data` による走査）の結果が、両系列で交わる |
| MG2 | 帳簿全体に効く記録（締め・再開・方針・勘定科目・会計年度・帳簿設定）が一方の系列にあり、もう一方の系列にも Tx がある | イベントの種類で判定 |
| MG3 | 確定した順序で再生した結果が、第 7 章の検証で Error になる（転記キーの重複、過剰消込、締め済み期間への転記 等） | 再生後に `checkBook` を実行 |

**競合の解決：** OWL は既存の Tx を書き換えない。利用者は次のどちらかで解決する。
- Git の操作（`git merge --abort`、一方の系列の Tx を除いたコミットへの復帰）で、一方の系列を外す。
- 外した系列の操作を、統合後の帳簿にコマンドとしてやり直す。

**並べる順序：** 競合がなければ、次の規則で決定論的に決める（統合 Tx の `order` に記録する）。
- 統合を実行する端末の系列を先にし、取り込む系列を後にする。

**例外を作らない：** 片方だけの判断・訂正を自動で調整する（例：同じ事実の改訂番号を振り直す）ことはしない。改訂番号は判断の時点で決まりイベントに含まれるので、振り直すと記録の意味が変わるためである。

MG1・MG2 は、単一利用者が主な対象であることを前提にした保守的な規則である。分散運用が増えたら、可換な操作（異なる対象への証憑の関連付け 等）を MG1 から除外する。

**実装での決定（Step 0）：**
- MG1 は「変更」だけでなく「参照」も競合とする。同じ事実への二つの判断、同じ資源の二重の償却など、二重処理の危険も防ぐためである。勘定科目の変更は MG2 で扱い、科目の使用は競合にしない。
- MG3 は、統合した帳簿の Error の指摘のうち、どちらの系列の帳簿にもなかったものだけを競合とする（下書きの仕訳 CHK-JNL-01 のように、一方の系列に既にある Error で統合を止めない）。
- 末端が 3 つ以上のときは、端末の系列とそれ以外のすべての系列を一度に統合する。取り込む系列どうしの MG1・MG2 は判定しない（MG3 は判定する）。
- 通常のコマンドの操作では、MG1 を通過して MG3 だけで止まる場面をまだ作れていない。MG3 は統合の判定に組み込み、`newErrors` を単体でテストしている。

### 6.6 クラッシュ後の復旧

| 中断した箇所 | 残るもの | 扱い |
| --- | --- | --- |
| 手順 1〜2 | ロック | `owl status` で保持者を表示し、`owl unlock --force` で利用者が解除する |
| 手順 3 | 一時名の証憑、または本来の名前の証憑 | 一時名のものは `.owl/tmp` の残骸として報告し、削除できる。本来の名前のものは「どの Tx からも参照されない証憑」として Info（CHK-INT-13）。次の登録で再利用する |
| 手順 4 | `.owl/tmp/<Tx ID>.json` | Tx は存在しない扱い。残骸として報告する。自動では削除しない |
| 手順 5 の後 | 完全な Tx | 有効。名前の変更は原子的なので、不完全な Tx ファイルは生じない |
| ファイルの破損（外部要因） | 復号できない Tx | 読込を拒否し、ファイルと位置を示す。Git から復元するよう案内する |

### 6.7 形式の版管理

- 版は 3 段階で持つ。
  - 帳簿の形式：`owl.toml` の `book.format`
  - Tx の形式：`format`
  - イベントの形式：イベントごとの `v`
- 読込時に、旧い版を最新の版へ変換する関数（アップキャスタ）を通す。既存のファイルは書き換えない。
- 新しすぎる版、未知のイベント種類は読込を拒否し、OWL の更新を案内する。
- 今回の改修でイベント型にフィールドを足しても、保存済みのデータはまだないので、版は 1 から始める。

### 6.8 必要な依存ライブラリ

| ライブラリ | 用途 | 状態 |
| --- | --- | --- |
| aeson | JSON の符号化・復号 | **新規**（BSD-3）。freeze に追加が必要 |
| directory, filepath, process | ファイル操作・Git の呼び出し | freeze 済み（推移的依存）。直接の依存に加える |
| unix（POSIX）/ Win32（Windows） | ディスクへの同期 | GHC 付属。OS ごとの条件付き依存に加える |

---

## 7. 既存コードへの変更一覧

`[新]` は新しいモジュール、それ以外は既存のモジュールへの変更である。改修順序は回答 §11 に従う。

### Step 0：JSON の Tx の保存・再生・Git 統合プロトコル

| モジュール | 変更 |
| --- | --- |
| Domain/Book | `TxHeader` の親を `TxLink` に置き換える。`replayTransaction` を足す |
| Domain/Event | `touchedRecords`（MG1）・`isBookWide`（MG2）を足す。ドメインの型は `Generic`・`Data` を導出する |
| Infrastructure/Codec [新] | 全イベントの JSON 符号化・復号・アップキャスタ |
| Infrastructure/TxStore [新] | 書込手順（§6.2）とロック |
| Domain/Book/Transaction [新] | `TxLink`・`TxHeader`・`linearize`（純粋）。読込（列挙・復号・再生）は TxStore が行う |
| Infrastructure/Git [新] | `git` コマンドの呼び出し（commit・ls-tree）。cat-file は必要になった段階で足す |
| Application/Command/Merge [新] | MG1〜MG3 の判定と統合 Tx の作成（純粋）。CLI の `owl merge` は P1 のまま |

### Step 1：事実の改訂と会計判断の変更区分

| モジュール | 変更 |
| --- | --- |
| Domain/Shared/Change [新] | `ChangeCategory` |
| Domain/Fact | `knownOn`（事実・改訂・取消）、`RevisionKind`、`Modifies` |
| Domain/Assessment [新] | 評価判断の集約。誤謬の評価だけ（重要性判断は Step 3） |
| Domain/Decision | `inputChange`、規則 C1〜C6、評価の参照、`staleDecisions` の拡張 |
| Domain/Shared/Id・Ref | `KAssessment`、`RefAssessment`（表示の接頭辞 `ASM-`） |
| Domain/Book・Event | Assessment の配線 |
| Application/Port・Command | **変更：** RecordFact、RecordObservedFact、ReviseFact、RetractFact、LinkFacts、ProposeDecision、RecordDecision、SupersedeDecision<br>**新規：** Assessment/{Propose, Confirm, Record, Withdraw, Supersede}Assessment |

### Step 2：仕訳の訂正・取消・差額修正

| モジュール | 変更 |
| --- | --- |
| Domain/Ledger/JournalEntry | `CorrectionOf`・`AdjustmentOf`、K1〜K8、`ClosingAdjustment` への改名 |
| Domain/Ledger/Journal | `Correct`・`Adjust` コマンド |
| Domain/Correction | 消込を伴う訂正（K9） |
| Domain/Decision | `JournalTarget.amends`（`Correct` / `Adjust` と対象仕訳） |
| Domain/Asset | `Adjustment` を `ClosingAdjustment` に改名（2 か所） |
| Application/Port・Command | **新規：** Journal/CorrectJournal、Journal/AdjustJournal（判断と仕訳を一つの Tx で） |

### Step 3：重要性判断

| モジュール | 変更 |
| --- | --- |
| Domain/Assessment | `MaterialityAssessment`、規則 M1・M2、比率の計算 |
| Application | Assessment のリクエストに重要性の内容を追加 |

### Step 4：過去時点の照会

| モジュール | 変更 |
| --- | --- |
| Query/History [新] | `asRecordedAt`、`knowledgeAt`、Tx ヘッダ付きのイベント列を入力とする射影の基盤 |
| Query/DecisionExplanation [新] | 判断・評価判断について、その Tx の時点の状態で答える |

### Step 5：報告版・修正再表示・組替え

| モジュール | 変更 |
| --- | --- |
| Domain/Reporting | 注記・表題・系譜、承認・交付、RV1〜RV7、期間別影響額の集計、組替え |
| Domain/Policy | `transition` |
| Domain/Decision | `inputPeriodEffects`、`inputImpracticable`、RS1〜RS3 |
| Domain/Book/StandardChart | 過年度修正の資本の科目 |
| Application/Port・Command | **変更：** FinalizeReport、AdoptPolicyVersion<br>**新規：** Reporting/{ApproveReport, IssueReport, RestateReport, ApplyRetrospectively, ReclassifyReport} |
| Query/ReportVersionView・SubsequentEventView [新] | 報告版の系譜と段階、後発事象の日付関係 |

### Step 6：TraceGraph・ImpactView

| モジュール | 変更 |
| --- | --- |
| Query/TraceGraph [新] | Evidence → Fact → Decision → Journal → Report と、その逆方向の探索。既出ノード・省略の明示 |
| Query/ImpactView [新] | 影響先の列挙だけを返す。修正再表示・修正申告の要否は返さない |

### Step 7：SQLite の読み取りモデル

必要と判断した場合だけ行う。性能評価（設計 12.4）の結果で判断する。

### 文書の更新

| 文書 | 更新内容 |
| --- | --- |
| 基本設計書 | 6.5・6.7・6.8・6.12・6.14 を更新し、6.17 Assessment を追加。9 章を本書 §6 で置き換え |
| 要件定義書 31.1 | REQ-CHG-004（変更区分・評価判断・報告版の承認と交付・修正再表示・遡及適用・組替え・Known Time）を追加 |
| CLAUDE.md §3 | Assessment コンテキストを追記 |
| 本書・Phase 1 レビュー | 状態を承認済みに更新 |

**既存テストへの影響：** 構成子を直接使うテストに、新しいフィールドの補完が要る（`knownOn`・`change` 等）。`Adjustment` の改名も同様である。振る舞いは変えず、726 件を維持する。

---

## 8. テスト計画

### 8.1 方針

- 各 Step を TDD で進める。RED を確認し（件数の欠けがないことも確かめる）→ GREEN → REFACTOR → fourmolu。
- 最初から通ったテストは、実装を意図的に壊して落ちることを確かめる（変異テスト）。
- 単体の規則は各集約の Spec に置き、ユースケースは Application の Spec（ユースケースごと）に置く。
- 会計シナリオ A〜J は `test/Owl/Scenario/` に置き、Application のハンドラを順に呼んで検証する。
- テスト名に、規則 ID（K1、RV3 等）と要件 ID を含める。

### 8.2 Step ごとのテスト

| Step | 正常系 | 異常系・境界 | 性質テスト |
| --- | --- | --- | --- |
| 0 | 保存 → 読込 → 再生で同じ状態になる。分岐の検出。統合 Tx の作成。一時 Git リポジトリでのコミット・ブランチ・統合（git がなければ pending） | 新しすぎる版・未知のイベント・帳簿 ID の不一致・親の欠落・Tx の重複を拒否する。ロック中の書込、Stale の検出。一時ファイルの残骸。MG1〜MG3 をそれぞれ拒否し、競合のない統合は受理する | 全イベント構成子の符号化 → 復号の往復（構成子ごとに `cover`）。`linearize` がファイルの列挙順に依存しない |
| 1 | 改訂の種類と Known Time の記録、省略時の既定値。`Modifies`。変更区分付きの判断の改訂。誤謬の評価の 3 つの結論 | Known Time が記録日より後。`Modifies` の自己参照・循環・重複。C1〜C5 の違反。E1〜E4 の違反（Approved の報告がない `PriorPeriodError` 等）。確定していない評価への参照 | 改訂で Stale になった判断の改訂でも、変更区分が利用者の入力どおりになる（C6） |
| 2 | 訂正（N が Active、元は取り消し済み）。差額修正の複数回。多明細の一部訂正を、訂正と差額修正の両方で行い、同じ正味の効果になる。当期訂正・再開訂正の表示 | 二重訂正、訂正済み仕訳の再訂正（K3）、差額修正を持つ仕訳の単独取消（K4）、差額修正への差額修正（K6）、反対仕訳の訂正、日付の違反（K7）、効果のない訂正（K8）、消込のある仕訳（K9）、判断なしの訂正（K10） | 訂正グループの正味の効果（§3.3）。訂正・差額修正・取消をどう組み合わせても J1 と残高の整合を保つ |
| 3 | 定量と定性の要素、集約評価、比率の計算、判断者と確定者（Tx の主体）の記録 | 基準額 0（比率は Nothing）。結論の未入力。未確定または `NotAnError` の評価を対象にする（M1） | 比率が結論に影響しない（同じ要素で結論を変えても受理する） |
| 4 | `asRecordedAt` が Tx の前方部分の再生と一致する。後から記録した、Known Time の早い事実が `knowledgeAt` に現れる。判断の説明がその Tx の時点の情報で答える | 判断の後に記録した事実の改訂が、判断の説明に混ざらない | `asRecordedAt` の結果に、指定時点より後の Tx のイベントが含まれない |
| 5 | Finalized → Approved → Issued（複数交付）。Restated・Retrospectively applied・Reclassified の各報告版。実務上算定できない年度の扱い | RV1〜RV7、RS1〜RS3 の違反。交付済みの版の差し替え。未交付の版の修正再表示。前提（評価・重要性判断・`transition`）を欠く処理 | 修正再表示の後も、元の As-reported の数値と digest が変わらない。組替えで金額の合計が変わらない。年度ごとの影響額の貸借一致 |
| 6 | 証憑から報告版へ、報告版から証憑への双方向の経路。事実の改訂から、影響する判断・仕訳・報告版を列挙する | 循環・既出ノードの表示（SeenAbove）。省略件数の表示。過去時点の指定で、後から付いた関係を表示しない | 上流の探索と下流の探索が互いの逆になる（A が B の上流にあるなら、B は A の下流にある） |

### 8.3 会計シナリオ（ケース A〜J）

| ケース | シナリオ | Step |
| --- | --- | --- |
| A 通常の取引 | 証憑の登録 → 事実 → 判断 → 仕訳 → 証憑の関連付け → 報告の数値から証憑まで追跡 | 6（追跡部分） |
| B 事実の誤登録 | 金額を誤って記録 → `CorrectsRecord` で改訂（Known Time 付き） → 判断が Stale → `ErrorCorrection` の判断で訂正仕訳。元の版・訂正後の版・理由・知った日をたどれる | 1・2 |
| C 契約変更 | 当初の契約 → 変更の事実を新たに記録し `Modifies` で関係付ける → 元の事実は改訂されていない | 1 |
| D 会計判断の変更 | 事実を変えずに、判断を `EstimateChange` / `PresentationChange` 等で改訂する | 1 |
| E 見積りの変更 | 耐用年数の変更（`ReviseEstimate` が `EstimateChange` を記録） → 過去の償却は不変で、以後の予定だけが変わる | 1 |
| F 過年度誤謬 | 交付済みの FY2027 の財務諸表 → 誤謬の発見（評価：`PriorPeriodError`） → 重要性判断 → 当期の訂正仕訳（過年度修正の科目）と期間別影響額 → Restated の報告版。As-reported は不変 | 1・2・3・5 |
| G 重要性判断 | 定量・定性・集約評価と結論、判断者と確定者、改訂の履歴 | 3 |
| H 税務との差異 | 延期。事実を共有したまま、判断・記録を観点ごとに持てることだけを境界のテストとして残す（Tax コンテキストの実装時に拡張） | — |
| I 過去時点の再現 | `asRecordedAt`（締めの時点）、`knowledgeAt`、交付済みの報告版（As-reported）を、それぞれ別の答えとして得る | 4・5 |
| J 影響範囲の追跡 | 事実の改訂 → 影響する判断・仕訳・交付済みの報告版を列挙する。修正再表示の要否は答えない | 6 |

---

## 9. 承認をお願いしたい事項

1. **依存ライブラリ：** aeson の追加と、directory・filepath・process・unix/Win32 の直接依存化。`cabal.project.freeze` の更新が要る（CLAUDE.md §2 で固定しているため）。
2. **評価判断：** Assessment を新しいコンテキスト・集約として作り、誤謬の評価と重要性判断を一つの集約の和型で持つこと（§1.3）。
3. **判断を経由する訂正：** 訂正・差額修正は判断（`change` 付き）を経由して作り、手動の反対仕訳だけは従来どおり理由だけで行えること（K10）。
4. **改名：** `EntryKind.Adjustment` を `ClosingAdjustment` に改めること（§3.4）。
5. **報告済みの境目：** 過年度誤謬の判定（E2・E3）の「報告済み」を Approved 以上とすること。
6. **遡及処理の金額：** 判断に期間別影響額として明示し、整合性の規則（RS1〜RS3）で検証すること（§5.2）。台帳の訂正仕訳を機械的に帰属させない。
7. **統合の規則：** MG1・MG2 の保守的な規則で始めること（§6.5）。
8. **認識時点の照会：** `knowledgeAt` を「利用者の申告に基づく照会」として、`asRecordedAt` と名前を分けること（§5.5）。
