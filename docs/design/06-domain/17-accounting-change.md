# 6.17. Accounting Change（会計上の変更・評価判断・報告版）

会計上の変更を、一つの列挙型ではなく、問いの異なる 5 つの軸に分けて表す。分類から処理を自動では選ばない。分類は「矛盾を拒否する」規則でだけ検証する（FR-CHG-*、FR-COR-011〜013、FR-RPT-019〜027、FR-HIS-013〜014）。

## 6.17.1. 全体像

```
 Evidence ◄── EvidenceLink / Waiver ── 事実・判断・評価判断・仕訳・報告版
 Ingestion: Observation ──Identifies──► BusinessEvent（経済的事実）
                                          knownOn
                                          revisions：kind・knownOn・reason
                                          FactLink：Settles / Returns / Refunds / RelatedTo / Modifies
 Policy: PolicyVersion（transition：Prospective | Retrospective）
            │
            ▼
 Assessment（評価判断）
   ErrorAssessment：誤謬か、過年度誤謬か
   MaterialityAssessment：重要性
            │ ErrorCorrection が参照する
            ▼
 AccountingDecision
   change：会計上の変更区分
   periodEffects：遡及処理の期間別影響額
   JournalTarget.amends：訂正の方式と対象仕訳
            │
            ▼
 JournalEntry
   origin：FromDecisions / Manual / ReversalOf / OpeningBalance / CorrectionOf / AdjustmentOf
   kind：Regular / Opening / ClosingAdjustment / Reversal
            │ 確定明細
            ▼
 FinalizedReport（報告版）
   notes・title・lineage・approval・issuances
```

| 概念 | 答える問い | 集約 |
| --- | --- | --- |
| 経済的事実 | 何が起きたか。いつ知ったか | BusinessEvent（6.5） |
| 評価判断 | 誤謬か。重要か | Assessment |
| 会計判断 | どう認識・分類・測定するか。どんな会計上の変更か | AccountingDecision（6.7） |
| 会計記録 | 帳簿に何を記録したか。何を直したか | JournalEntry（6.8） |
| 報告版 | 何を確定し、承認し、誰に出したか | FinalizedReport（6.12） |

## 6.17.2. 時間概念

すべての記録にすべての時刻を持たせない。知った日と記録した日がずれ得る記録にだけ、Known Time を置く。

| 時間 | 意味 | 置き場所 |
| --- | --- | --- |
| Effective Time | 経済的な効力・会計上の適用の日 | 事実の `FactDates`、判断の `effectiveOn`、仕訳の会計日、期間別影響額の年度 |
| Known Time | 組織がその情報を知った日 | 事実・改訂・取消の `knownOn`、誤謬の評価の `errorKnownOn` |
| Recorded Time | OWL に記録した日時 | Tx の `recordedAt`。順序の根拠ではない（順序は Tx DAG、9.3） |
| Decided Time | 判断した日 | 判断・評価判断の `decidedOn` |
| Issued Time | 承認・公表・提出・交付の日 | 報告版の `approvedOn` と、交付ごとの `issuedOn` |

- `knownOn` は省略できる。省略した場合は記録 Tx の記録日（帳簿の時間帯で日付にした値）とし、「省略」であることも記録する（FR-HIS-013）。
- `knownOn` は記録日より後の日付にできない。

## 6.17.3. 変更の 5 つの軸

| 軸 | 問い | 型 | 置き場所 | 決め方 |
| --- | --- | --- | --- | --- |
| ① 情報の変化 | 記録した事実の情報の何が変わったか | `RevisionKind = CorrectsRecord \| AddsInformation` | 事実の改訂 | 利用者の入力 |
| ② 会計上の変更区分 | 会計上、どの種類の変更か | `ChangeCategory` | 会計判断の `change` | 利用者の入力と整合性の検証 |
| ③ 誤謬の評価 | 誤謬か。過年度誤謬か | `ErrorConclusion` | 評価判断 | 3 つの問いへの回答と結論 |
| ④ 処理の方法 | 記録・報告をどう直すか | 仕訳の Origin、判断の Supersede、報告版の lineage | 記録の構造 | 利用者の選択 |
| ⑤ 期間・報告上の状態 | 影響する期間はどんな状態か | `AffectedPeriod`、報告版の段階 | 導出（誤謬の評価では凍結） | 導出のみ |

```haskell
-- Owl.Domain.Shared.Change
data ChangeCategory
    = PolicyChange PolicyRef                   -- 会計方針の変更（新しい版）
    | EstimateChange                           -- 会計上の見積りの変更
    | PresentationChange                       -- 表示方法の変更（分類・表示区分）
    | ErrorCorrection (NonEmpty AssessmentId)  -- 誤謬の訂正。確定した誤謬の評価を参照する
    | NotAnAccountingChange                    -- 会計上の変更にも誤謬にも当たらない更新（概算額から確定額へ 等）
```

| 用語 | 表すもの | 置き場所 |
| --- | --- | --- |
| Error Correction | 会計上の変更区分 | ② `ErrorCorrection`（③ の評価を参照） |
| New Information | 情報の変化 | ① `AddsInformation`。判断の側は ② の `EstimateChange` か `NotAnAccountingChange` |
| Accounting Policy Change | 会計上の変更区分 | ② `PolicyChange` |
| Change in Accounting Estimate | 会計上の変更区分 | ② `EstimateChange` |
| Presentation Change | 会計上の変更区分 | ② `PresentationChange`。報告版の `Reclassifies` |
| Prior Period Error | 評価の結論 | ③ `PriorPeriodError` |
| Reversal / Correction / Adjustment | 処理の方法 | ④ `ReversalOf` / `CorrectionOf` / `AdjustmentOf` |

## 6.17.4. 評価判断（Assessment）

重要性判断と誤謬の評価は、AccountingDecision に載せない。Decision の不変条件（処理区分が方針で対応済みか、結果が仕訳になるか、判断時点の事実の版）が当てはまらず、判断の対象も事実とは限らないためである。ライフサイクル（提案 → 確定 → 改訂・取下げ）は同じなので、コンテキスト **Assessment** に一つの集約を置き、内容を和型で持つ。

```haskell
data Assessment = Assessment            -- 集約ルート。構成子は非公開
    { assessmentKey :: AssessmentId
    , content :: AssessmentContent
    , reason :: Reason
    , standards :: [StandardRef]        -- 適用した基準（IAS 8、IAS 1 等）
    , policy :: Maybe PolicyRef         -- 判断日に適用される方針（自動設定）
    , assessedBy :: Actor               -- 判断者。確定者は確定 Tx の主体
    , decidedOn :: Day
    , status :: AssessmentStatus        -- Proposed | Confirmed | Superseded AssessmentId Reason | Withdrawn Reason
    }

data AssessmentContent
    = ErrorContent ErrorAssessment
    | MaterialityContent MaterialityAssessment

data ErrorAssessment = ErrorAssessment
    { errorSubjects :: NonEmpty EntityRef        -- 誤りと考える記録（仕訳・判断・事実）
    , errorKnownOn :: Day
    , affectedPeriods :: [AffectedPeriod]        -- 判断時点に導出し、凍結する
    , informationExisted :: Answer               -- 当時、その情報は存在したか
    , reasonablyObtainable :: Answer             -- 当時、合理的に入手し考慮できたか
    , originalJudgementReasonable :: Answer      -- 当時の判断は、当時の情報に照らして合理的だったか
    , errorConclusion :: ErrorConclusion
    }

data Answer = Yes Text | No Text | Undetermined Text
data ErrorConclusion = PriorPeriodError | CurrentPeriodError | NotAnError

data AffectedPeriod = AffectedPeriod
    { affectedPeriod :: PeriodId
    , closedBy :: Maybe CloseId                  -- 判断時点で有効な締め
    , reportedIn :: [(ReportId, ReportStage)]    -- 判断時点の報告版と段階（Finalized / Approved / Issued）
    }

data MaterialityAssessment = MaterialityAssessment
    { materialityTargets :: NonEmpty AssessmentId   -- 判断対象の誤謬（確定した ErrorAssessment）
    , consideredWith :: [AssessmentId]              -- 集約して評価した、他の未訂正の誤謬
    , quantitative :: [QuantitativeMeasure]
    , qualitative :: [QualitativeFactor]
    , materialityConclusion :: Materiality          -- Material | NotMaterial（判断者が決める）
    }

data QuantitativeMeasure = QuantitativeMeasure
    { measureName :: Text, misstatement :: Money
    , benchmarkName :: Text, benchmark :: Money
    , ratio :: Maybe Rational }                     -- 参考値。基準額が 0 なら Nothing

data QualitativeFactor = QualitativeFactor { factor :: FactorKind, present :: Bool, note :: Text }

data FactorKind
    = TurnsProfitIntoLoss | ChangesTrend | Fraud | LegalViolation | RelatedParty
    | EarningsManagement | AffectsUsersDecisions | OtherFactor Text
```

- 影響期間・締めの状態・報告版の段階は、対象の記録の会計日・適用日から判断の時点で導出して凍結する。入手可能性・合理性の 3 つの問いへの回答と結論は判断である。
- 比率は計算して記録するが、結論の入力は必須で、計算結果から推定しない。
- 定性の要素は、`present = False` でも残す（検討したが該当しなかったことが分かる）。
- 確定した誤謬の評価を改訂すると、それを参照する確定判断と重要性判断は要再判断として導出する（`staleDecisions` を拡張する）。

## 6.17.5. 整合性の規則

decide で検証する。いずれも矛盾を拒否する規則であり、分類から処理を選ばない。

| ID | 規則 | 要件 |
| --- | --- | --- |
| C1 | `SupersedeDecision` には `change` が必須 | FR-CHG-001 |
| C2 | 訂正・差額修正（`amends`）を伴う判断には `change` が必須 | FR-CHG-001, FR-COR-011 |
| C3 | `ErrorCorrection` が参照する評価は、存在し、確定済みで、誤謬の評価であり、結論が `NotAnError` でないこと | FR-CHG-001 |
| C4 | `PolicyChange v` の v は、新しい判断に適用される方針の版と一致すること | FR-CHG-001 |
| C5 | `EstimateChange` で改訂する旧判断は、種類が Estimate または Measurement であること | FR-CHG-001 |
| C6 | 事実の改訂の種類（①）から ② を推定しない。改訂で要再判断になった判断の改訂でも、② は利用者が選ぶ | FR-CHG-001 |
| E1 | `informationExisted = No` なら、結論は `NotAnError` でなければならない | FR-CHG-002 |
| E2 | `PriorPeriodError` には、影響期間の少なくとも一つが Approved 以上の報告版の対象であることを要する | FR-CHG-002 |
| E3 | `CurrentPeriodError` は、影響期間に Approved 以上の報告版がない場合に限る | FR-CHG-002 |
| E4 | 3 つの問いへの回答は必須。`Undetermined` は説明付きで許す | FR-CHG-002 |
| M1 | 重要性判断の対象と集約対象は、確定した誤謬の評価で、結論が `NotAnError` でないこと | FR-CHG-003 |
| M2 | 重要性の結論は入力必須。比率は参考値としてだけ計算する | FR-CHG-003 |

E2・E3 の「報告済み」の境目は Approved とする。IAS 8 は「公表の承認」を基準にしているためである。

## 6.17.6. 仕訳の訂正方式

```
 Draft ─edit─► Draft    Draft ─discard─► (破棄)    Draft ─post─► Posted(Active)

 Posted(Active) ─Reverse─► Reversed（R：反対仕訳、ReversalOf）
 Posted(Active) ─Correct─► Corrected（R1..：グループ全体の反対仕訳 ＋ N：CorrectionOf、Active）
 Posted(Active) ─Adjust──► Active のまま（A：AdjustmentOf、Active。複数可）
```

**訂正グループ**：元仕訳と、それを対象とする有効な差額修正をまとめたもの。訂正（Correct）はグループ全体を取り消す。

状態の保存は最小限にする。`reversedBy` を訂正で取り消された仕訳にも使い、「訂正済み」は N の `CorrectionOf` から（`correctedBy`）、有効な差額修正の一覧は `AdjustmentOf` から（`activeAdjustments`）導出する。

訂正の反対仕訳の識別子は、アプリケーション層が `correctionGroup`（根と有効な差額修正）の各仕訳に割り当てて判断の仕訳の指定（`JournalTarget.targetReversals`）で渡す。グループが要求の後に変わっていれば、ドメインが `CorrectionGroupMismatch` で拒否する。訂正・差額修正の仕訳は作成と同時に転記し、判断の確定で転記しない指定は拒否する（`AmendmentRequiresPosting`）。下書きとして訂正・差額修正の由来を持つ仕訳は作れない（`AmendmentOnlyViaCommand`）。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| K1 | 訂正・差額修正の対象は、確定済みで取り消されていないこと。種類が Reversal でなく、由来が `AdjustmentOf` でないこと（グループの根を指す） | FR-COR-011 |
| K2 | 訂正は一つの Tx で行う。根と有効な差額修正をすべて反転した反対仕訳と、新しい仕訳 N を作り、すべて転記する | FR-COR-011, NFR-REL-001 |
| K3 | 訂正済み（取り消された）仕訳を再訂正できない（`AlreadyReversed`）。N は通常の仕訳として再訂正できる | FR-COR-012 |
| K4 | 有効な差額修正を持つ仕訳は、単独で取り消せない（`HasActiveAdjustments`） | FR-COR-012 |
| K5 | 差額修正は、それ自体で J1〜J5 を満たす。同じ根に何回でも行える | FR-COR-011 |
| K6 | 差額修正を差額修正の対象にはできない | FR-COR-011 |
| K7 | 訂正・差額修正の会計日は、元仕訳の会計日以降で、Open な期間内にあること | FR-COR-009 |
| K8 | 訂正で、N がグループの正味の効果と同じなら拒否する（`NoEffectiveChange`）。正味の効果は科目・取引先・期日・資源ごとの借方を正とした合計で、摘要・メモ・会計日は含めない | FR-COR-011 |
| K9 | 取り消す仕訳（根・差額修正）に有効な消込があれば J10 を適用して拒否する（`HasActiveClearings`）。利用者が消込を明示的に取り消してから訂正する | FR-COR-008 |
| K10 | 訂正・差額修正は判断（`change` 付き）から生成する。手動の反対仕訳（`ReverseJournal`）は理由だけで行える | FR-COR-011 |
| K11 | 締め済み期間の記録の訂正は、当期訂正と再開訂正を導出で区別して表示する（`correctionTiming`）。記録の構造は同じ。訂正を記録した時点の区別は、その Tx までの状態（`asRecordedAt`）で導出する | FR-COR-013 |

- **当期訂正**：元仕訳の期間が締め済みのまま、後の Open な期間に訂正を記録した。「前期間（対象期間）の訂正」と表示する。
- **再開訂正**：元仕訳の期間を再開し（`Reopened` の締めがある）、その期間内に訂正を記録した。「締め（CLS-…）を再開して訂正」と表示し、再開理由を添える。
- **多明細の部分訂正**：訂正（正しい全明細を N に書く）か差額修正（差額だけを書く）を使う。明細単位で取り消す操作は作らない。部分的な反転は貸借一致（J1）が成り立たない中間状態を生むためである。
- **性質**：訂正グループの記録をすべて合計した正味の効果は、訂正前は「根 ＋ 有効な差額修正」、訂正後は「N」と一致する。
- 決算整理の種類は `ClosingAdjustment` とし、差額修正の `AdjustmentOf` と取り違えない。

## 6.17.7. 報告版のライフサイクル

```
 FinalizeReport・締め・Restate・ApplyRetrospectively・Reclassify
        │
        ▼
    Finalized ──ApproveReport──► Approved ──IssueReport──► Approved（交付 1 回目＝Issued）
                                                        └─IssueReport──► 交付 2 回目以降（提出先ごと）
    Finalized / Approved（未交付）◄── 新しい版の Replaces が指す ＝ 置き換え済み（導出）
```

```haskell
ReportFinalized FinalizedReport                -- 注記・表題・系譜を含む
ReportApproved ReportId Day                    -- 承認日。承認者は Tx の主体
ReportIssued ReportId Issuance

data Issuance = Issuance
    { issuedOn :: Day
    , channel :: IssueChannel                  -- Publication | Submission | Delivery
    , recipient :: Text
    , externalRef :: Maybe Text                -- 受付番号など
    , issueNote :: Maybe Text }

data ReportLineage
    = Original
    | Replaces ReportId Reason                                 -- 未交付の版の差し替え
    | Restates ReportId (NonEmpty DecisionId)                  -- 修正再表示
    | RetrospectivelyApplies ReportId PolicyRef (NonEmpty DecisionId)
    | Reclassifies ReportId Reason                             -- 表示方法の変更による組替え
```

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| RV1 | Finalized 以降、内容（数値・注記・表題・仕様・基準 Tx・系譜・digest）は変更できない | FR-RPT-021 |
| RV2 | 承認できるのは未承認の Finalized の版だけ。承認日は対象期間の末日以降 | FR-RPT-019 |
| RV3 | 交付できるのは承認済みの版だけ。交付日は承認日以降。交付は何回でも記録できる | FR-RPT-020 |
| RV4 | `Replaces` が指せるのは未交付の版だけ | FR-RPT-022 |
| RV5 | `Restates` / `RetrospectivelyApplies` / `Reclassifies` が指せるのは交付済みの版だけ | FR-RPT-023〜025 |
| RV6 | 締めで作る報告は Finalized で止まる。承認・交付は任意 | FR-RPT-019 |
| RV7 | 同じ仕様・同じ基準 Tx・同じ系譜の確定は一つ | FR-RPT-016 |

報告版に凍結する項目：対象期間（`spec.range`）、報告物の種類（`spec.kind` と表題）、適用基準・方針（`policies`・`limitations`）、基準 Tx（`spec.at`）、報告数値（`figures`、寄与明細付き）、注記（`notes`）、仕様・計算の版（`spec.specificationVersion`）、digest（数値・注記・表題・系譜）、承認・交付の日時、報告物の識別情報（ID・表題・`externalRef`）、元の報告との関係（`lineage`）。

## 6.17.8. 修正した報告版

**原則**：どのビューも元の報告版を上書きしない。修正後の報告は新しい報告版として確定し、承認・交付の対象になる。修正後の数値は「凍結した As-reported の数値」と「確定した会計判断が明示した期間別影響額」から計算し、現在の台帳を再計算して訂正仕訳を会計日から元の期間へ機械的に帰属させない。台帳（確定仕訳）は変わらない。

```haskell
data PeriodEffect = PeriodEffect
    { effectYear :: FiscalYearId          -- 影響を帰属させる年度
    , effectAccount :: AccountId
    , effectAmount :: Money               -- その年度内の増減。借方を正とする
    , effectCalculation :: Maybe Calculation }

-- DecisionInput
inputPeriodEffects :: [PeriodEffect]
inputImpracticable :: Maybe (FiscalYearId, Reason)   -- これより前の年度は実務上算定できない
```

| ID | 規則 | 要件 |
| --- | --- | --- |
| RS1 | 年度ごとに、期間別影響額の借方と貸方が一致する | FR-CHG-005 |
| RS2 | 資産・負債の科目ごとに、過年度の影響額の累計が、当期の仕訳の同じ科目への影響と一致する | FR-CHG-005 |
| RS3 | 実務上算定できない年度を宣言した場合、それより前の年度の影響額を持てない。累積的な影響は宣言した年度の期首に帰属させる | FR-CHG-005 |

当期の仕訳は判断の明細として利用者が選ぶ。典型的には純資産の科目「過年度修正（期首利益剰余金の修正）」（付録A）と、影響を受ける資産・負債の科目に計上する。RS1 と RS2 が成り立てば、損益の影響の累計は純資産の修正額と一致する。

| ビュー | 定義 | 前提 | 計算 |
| --- | --- | --- | --- |
| As-reported | 実際に公表・提出・交付した内容 | 交付済みの報告版 | 凍結した数値をそのまま示す。再計算しない |
| Restated | 過年度誤謬の修正再表示 | 確定した判断が `ErrorCorrection` で `PriorPeriodError` の評価を参照し、その評価を対象とする確定した重要性判断がある（結論は問わない） | As-reported の数値に、判断の期間別影響額のうち対象範囲に属するものを加え、As-reported の科目の木で集計し直す |
| Retrospectively applied | 会計方針の遡及適用 | 方針の版の `transition = Retrospective`。判断が `PolicyChange v` | Restated と同じ計算。根拠は方針変更の判断 |
| Reclassified | 表示方法の変更による組替え | 理由。判断（`PresentationChange`）を任意で添える | 凍結した寄与明細と金額をそのまま使い、別の時点の科目体系の木で集計し直す。合計は変わらない |

- 修正した版は `AmendReport ReportId ReportEdition`（ユースケース `AmendReport`）で確定する。仕様と基準 Tx は元の版のものを引き継ぐ。表示行は科目 ID（`figureAccount`）を持ち、影響額と組替えは科目コードではなく科目 ID で行と対応させる（科目コードは後から変わり得る）。凍結した版にない行への影響額は拒否する（`RestatedLinesMissing`）。
- 前提を満たさない判断は帳簿が拒否する：確定していない（`AmendmentDecisionUnavailable`）、誤謬の訂正でない（`RestatementNeedsErrorCorrection`）、参照する評価が重要性の判断のある過年度誤謬でない（`RestatementNeedsJudgedPriorPeriodError`）、方針の版が遡及適用でない（`PolicyNotRetrospective`）、方針の変更の判断でない（`RetrospectiveNeedsPolicyChange`）。
- 修正した版は台帳から再計算できないので、`verifyReport` は凍結した数値と digest の整合だけを確かめる。digest は影響額のある表示行だけで影響額を含め、既存の版の digest を変えない。
- 系譜の読み取りモデル `ReportLineageView`（FR-RPT-026）は、元の版へ遡る系譜・根拠の判断・承認と交付・各表示行の As-reported の数値・修正後の数値・元の寄与・期間別影響額を示す。
- 貸借対照表（ある日時点）は、その日が属する年度以前の影響額の累計を加える。損益計算書（期間）は、その期間の年度の影響額を加える。
- 修正後の各表示行には、元の寄与明細に加えて「期間別影響額（DEC-…）」を寄与として示す。
- 重要性の結論から処理を自動では決めない。状態表示では、重要と判断した過年度誤謬に修正再表示の報告版がない場合と、過年度誤謬の評価に重要性判断がない場合を Warning とする（CHK-CHG-01・02、FR-CHG-004）。
- 方針の版の適用開始日は PO2（最後に締めた期間より後）を維持する。遡及処理は方針の版の `transition` と判断の期間別影響額で表し、確定仕訳を変えずに報告版の層で行う。

## 6.17.9. 記録時点と認識時点

| 照会 | 意味 | 計算 | 厳密さ |
| --- | --- | --- | --- |
| `asRecordedAt`（Tx または日時） | その時点で OWL に記録されていた内容 | Tx DAG の、その時点までの部分を再生する | 厳密に再現できる |
| `knowledgeAt`（日付） | その日に組織が知っていたと記録された事実・評価 | 事実・改訂・取消・誤謬の評価のうち、Known Time がその日以前のもの。後から記録したものも含む | 利用者の申告に基づく。申告であることと、省略して既定値を使ったものを結果に明示する |

後発事象（`SubsequentEventView`）は分類を判断せず、日付の関係だけを示す。対象は、貸借対照表を含む報告版ごとに、事実の発生日または Known Time が「決算日の翌日から承認日まで」に入るもの（FR-RPT-027）。

## 6.17.10. テスト観点

- 改訂の種類と Known Time の記録、省略時の既定値。`Modifies` の自己参照・循環・重複の拒否。
- C1〜C6、E1〜E4、M1・M2、K1〜K11、RV1〜RV7、RS1〜RS3 のそれぞれの違反を拒否し、正当なものは受理する。
- 性質：訂正グループの正味の効果。訂正・差額修正・取消をどう組み合わせても J1 と残高の整合を保つ。
- 性質：比率が結論に影響しない。修正再表示の後も As-reported の数値と digest が変わらない。組替えで合計が変わらない。
- 性質：`asRecordedAt` の結果に、指定時点より後の Tx のイベントが含まれない。判断の後に記録した事実の改訂が、判断の説明に混ざらない。
- シナリオ：事実の誤登録 → 改訂 → 要再判断 → `ErrorCorrection` の判断で訂正仕訳。交付済みの FY2027 → 過年度誤謬の評価 → 重要性判断 → 当期の訂正仕訳と期間別影響額 → Restated の報告版（As-reported は不変）。
