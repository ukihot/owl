# 6.20. Preservation（法定保存）

法定保存では、保存すべきこと（保存義務）、実際に行ったこと（保存措置）、ファイルの所在（6.21）を分けて持つ。評価は規則（6.19）と納税者の属性（6.18）から純粋関数で行い、結果と根拠を記録する（FR-PRS-*、FR-ETX-*、FR-RET-*、FR-INS-*、FR-SCN-*）。

## 6.20.1. 集約

```haskell
data PreservationState                       -- 帳簿全体の集約（構成子は非公開）。証憑ごとの分類の履歴・保存義務・保存措置・運用の申告・評価

data PreservationObligation = PreservationObligation   -- 子（証憑 × 課税期間 × 書類の区分）
  { storedObligationId :: ObligationId
  , storedEvidence :: Id 'KEvidence
  , storedPeriod :: TaxPeriodId                -- 基準日を含む課税期間（6.18）
  , storedInput :: ObligationInput             -- 書類の区分・基準日・仕入税額控除との関係・欠損金の年度か
  , storedRetention :: NonEmpty RetentionRecord   -- 保存期間の計算の記録（新しいものが先頭。6.20.5）
  , storedStatus :: ActiveObligation | Released Reason [LegalRuleRef] }

data RetentionRecord = RetentionRecord        -- 計算の入力・規則の組の版・結果・再計算の理由
  { recordedInput :: RetentionInput, recordedRuleSet :: RuleSetVersion
  , recordedResult :: RetentionResult, recordedReason :: Maybe Reason }

data PreservationProfile
  = ElectronicTransactionPreservation | ScannerPreservation | ElectronicBookPreservation
  | TaxDocumentPreservation | NonStatutoryReference | PendingClassification

data PreservationRecord = PreservationRecord  -- 実施した保存措置（追記のみ）
  { recordId :: RecordId
  , recordEvidence :: Id 'KEvidence, recordObligation :: Maybe ObligationId
  , recordMeasure :: MeasureKind, recordPerformedAt :: UTCTime, recordPerformedBy :: Actor
  , recordDetail :: Text, recordLocation :: Maybe LocationId }

data MeasureKind
  = OriginalCaptured | OriginalStored | IntegrityVerified | StorageRetentionConfigured
  | AccessTested | BackupVerified | SearchIndexBuilt | CorrectionRecorded
  | DeletionPrevented | ExportedForInspection
  | TamperPrevention TamperMeasure            -- 6.20.3

data ComplianceAssessment = ComplianceAssessment   -- 評価の記録（追記のみ）
  { complianceId :: ComplianceId
  , complianceEvidence :: Id 'KEvidence
  , complianceResult :: ComplianceResult
  , complianceRules :: [LegalRuleRef]         -- 版と確認状態
  , complianceRuleSet :: Maybe RuleSetVersion
  , complianceFindings :: [Finding]           -- 要件ごとの充足・不充足・判断不能と、その理由（6.20.4）
  , complianceLocations :: [LocationFact]     -- 評価に使った所在の状態と確認時刻
  , complianceEvaluatedAt :: UTCTime
  , complianceSupersedes :: Maybe ComplianceId }

data ComplianceResult = Compliant | PartiallyCompliant | NonCompliant | NotApplicable | NeedsReview | NotEvaluated
```

一つの証憑に複数の保存義務を関連付けられる。保存期間は義務ごとに持ち、証憑には最も長いものを導出して示す（FR-RET-003）。モジュールは `Domain.Preservation` に集約と `decide` を置き、値と子を `Preservation.{Classification,Retention,Obligation,Measure,Practice,Compliance}` に分ける。

## 6.20.2. 保存区分の判定

```haskell
classify :: AcquisitionMethod -> PreservationProfile
data Classification = Classification { classifiedProfile :: PreservationProfile, classificationBasis :: ClassificationBasis }
data ClassificationBasis = DerivedFromAcquisition AcquisitionMethod | ClassifiedByUser Reason
```

- 取得経路から決める。電子メール・ウェブ・電子インボイスなどで授受したものは電子取引、紙は書類、スキャンはスキャナ保存。拡張子やメディアタイプだけで決めない。
- 手入力・外部システムなど経路だけで決められなければ `PendingClassification` とし、利用者の分類を求める（`UserClassificationPending`）。利用者の分類の変更は履歴に残す。

## 6.20.3. 電子取引データ（FR-ETX-*）

```haskell
data TamperMeasure                   -- 電帳法施行規則 4 条 1 項の措置
  = TimestampReceived                -- タイムスタンプが付された後の授受
  | TimestampApplied                 -- 授受後のタイムスタンプの付与
  | CorrectionHistorySystem          -- 訂正・削除の履歴が残る（または訂正・削除できない）システム
  | ProcessingRegulation (Id 'KEvidence)   -- 訂正・削除の防止に関する事務処理規程（規程の証憑）
  | SpecifiedRecordSystem            -- 特定電磁的記録（令和 7 年度改正。税務上の効果の扱いは P1）
  | OtherMeasure Text                -- OWL が評価できない措置（要確認）

data SearchArrangement               -- 検索要件の扱い（FR-ETX-004）
  = SearchFunction                   -- 取引年月日・金額・取引先で検索できる
  | SalesThresholdExemption          -- 基準期間の売上高による免除（規則 etx.search-exemption.sales-limit）
  | OrganizedPaperOutput             -- 整理した書面を提示・提出する方法（etx.search-exemption.organized-output）
  | GraceMeasure                     -- 相当の理由がある場合の猶予措置（規則 4 条 3 項。etx.grace-measure）
  | OtherException Text              -- OWL が評価できない扱い（要確認）

data PracticeDeclaration = PracticeDeclaration   -- 課税期間ごとの運用の申告（DeclarePractice）
  { declaredArrangement :: SearchArrangement
  , declaredAnswers :: Map Condition Bool }       -- 規則の前提への利用者の回答
```

- 電子取引データは電子データのまま保存する。紙への出力だけを保存措置としない。
- 真実性の確保は、採用した `TamperMeasure` の記録（`TamperPrevention`）と業務の運用（利用者の申告）を合わせて評価する。OWL の追記型の記録とハッシュの一致だけで満たしたとしない（FR-ETX-002）。
- 検索要件の免除と猶予は、規則の前提（ダウンロードの求めに応じること・整理した書面・相当の理由など）への回答と、基準期間の売上高（6.18 の課税期間の属性）を規則で評価する。ダウンロードの求めに応じることは独立した扱いではなく、各免除の前提の一つとして規則に持つ。OWL に出力機能があることだけで免除を成立とはしない。前提を判断できなければ `NeedsReview`。
- 検索は確認済みの記載事項（6.3.2）で行う（読み取り側の `EvidenceSearchView`、9.13 の索引）。原本を取得できない場合は、検索できることだけを根拠に要件を満たしたとしない。
- 検索条件の取引先は Counterparty ID に解決して照合する。書類から確認した相手方の原文（`counterpartyName`）は検索結果に別項目として示し、マスタ参照と原文を混同しない（FR-MST-004）。

## 6.20.4. 評価

```haskell
data ComplianceInput = ComplianceInput
  { ciClassification :: Maybe PreservationProfile
  , ciObligations :: [PreservationObligation], ciRecords :: [PreservationRecord]
  , ciTaxProfile :: Maybe PeriodProfile       -- 取引の日を含む課税期間の属性
  , ciDeclaration :: Maybe PracticeDeclaration
  , ciLocations :: [LocationFact]             -- 所在の状態・観測時刻・最後にハッシュの一致を確かめた時刻（6.21）
  , ciTransactionDay :: Day, ciNow :: UTCTime
  , ciFreshness :: NominalDiffTime }          -- 原本の確認を新しいとみなす長さ

assessCompliance :: Maybe RuleSet -> ComplianceInput -> (ComplianceResult, [LegalRuleRef], [Finding])

data Finding = Satisfied Requirement | Unsatisfied Requirement Problem | Undetermined Requirement Problem
data Requirement = ClassifiedRequirement | ObligationRequirement | RetentionRequirement | OriginalRequirement
                 | TamperRequirement | SearchRequirement | DeclaredCondition Condition
                 | RuleRequirement RuleId | ProfileRequirement PreservationProfile
```

| 条件 | 結果 |
| --- | --- |
| 規則が下書き・見つからない、前提の値が欠ける、利用者の申告が必要な条件が未回答 | `NeedsReview` |
| 保存区分が未分類 | `NeedsReview` |
| 法令上の保存義務がない区分（`NonStatutoryReference`） | `NotApplicable` |
| OWL がまだ要件を評価しない区分（スキャナ保存・電子帳簿は P1） | `NotEvaluated` |
| 必要な要件の一部だけを満たした | `PartiallyCompliant` |
| 原本の所在が `Missing`・`Corrupted`、または必要な措置・申告がない | `NonCompliant` |
| 原本の最終確認が古い（`ciFreshness` を超える）、または確認していない | `NeedsReview`（「確認日時」を表示） |
| すべての要件を確認できた | `Compliant`（規則の確認状態を必ず添える） |

- 判断できない要件が一つでもあれば、満たさない要件があっても `NeedsReview` を優先する（判断できないものを適合にも不適合にも決めない）。
- 保存先が存在すること、ハッシュが一致すること、同期が完了したこと、過去に確認できたことだけでは `Compliant` にしない（FR-PRS-005）。
- 評価は記録として追記する（`AssessCompliance`）。規則の改正で過去の評価を書き換えない（6.19.4）。再評価は、その証憑の最新の評価だけを置き換え先に指定できる。
- 表示では、満たした要件と満たしていない要件を具体的に示し、利用者の設定・運用・保存先の構成に依存する要件を明示する。評価は税務当局の認定ではないことを表示する（FR-PRS-006）。

## 6.20.5. 保存期間

```haskell
data RetentionInput = RetentionInput
  { retentionTaxpayer :: TaxpayerType, retentionFiling :: Filing
  , retentionCategory :: DocumentCategory     -- 法定帳簿・その他の帳簿・決算関係書類・現金預金取引等関係書類・その他の書類
  , retentionBaseDay :: Maybe Day             -- 作成・受領の日
  , retentionBusinessYear :: DateRange        -- 基準日の属する事業年度（個人は暦年）
  , retentionConsumptionTaxPeriod :: Maybe DateRange   -- 免税事業者は Nothing
  , retentionDeductionClaimed :: Maybe Bool   -- 仕入税額控除の要件として保存するものか
  , retentionLossYear :: Maybe Bool           -- 法人の欠損金額が生じた事業年度か
  , retentionFilingExtension :: Int }         -- 確定申告書の提出期限の延長の月数

data RetentionResult = RetentionResult { retentionComponents :: [RetentionComponent], retentionGaps :: [RetentionGap] }
data RetentionComponent = RetentionComponent { componentStart :: Day, componentUntil :: Day, componentBasis :: LegalRuleRef }
data RetentionStatus = Retaining Day | Expired Day | RetentionNeedsReview [RetentionGap]

calculateRetention :: RuleSet -> RetentionInput -> RetentionResult
longestRetention :: RetentionResult -> Maybe RetentionComponent
retentionStatus :: Day -> RetentionResult -> RetentionStatus
```

- 起算日と年数は規則（`RetentionPeriod StartRule Years`）で決める。登録日からの固定年数で計算しない（FR-RET-001）。起算日の規則は 2 種類：個人の「翌年の決まった日（3 月 15 日）の翌日」と、法人・消費税の「期間の末日の翌日から決まった月数の後（申告期限の延長を加える）」。
- 保存義務は構成要素ごとに持つ：所得税・法人税の帳簿書類の保存（区分と申告の種類で年数が違う）、法人の欠損金の年度の延長、仕入税額控除の要件としての保存。複数あれば最も長いものを考慮する（FR-RET-003）。仕入税額控除との関係・欠損金の年度が分からなければ、短い方で決めずに `RetentionNeedsReview`。
- 規則が選べない・基準日がない・基準日が事業年度の外なら、期限を決めずに `RetentionNeedsReview`。
- 属性の訂正などで期間が変わる場合は、新しい計算結果として記録し、以前の結果との関係を残す（`RecalculateRetention`。結果が同じなら `RetentionUnchanged` で拒否。FR-RET-005）。

## 6.20.6. 保存期限後の扱い

- 期限を過ぎても自動で削除しない。`Expired` は「削除できるかもしれない」ことを示すだけである（FR-RET-004）。
- 削除の判定（`releaseBlockers`）と、実際の削除（例外的な削除、9.15）を分ける。`releaseBlockers` は、評価する日に、すべての保存義務を現在の規則で評価し直し、どれも続いていない場合だけ空を返す。
- 保存義務の解除（`Released`）は理由と規則の参照を持つ。

## 6.20.7. 訂正と保存義務

- 証憑の訂正・取下げ・関連付けの解除・Waiver の宣言は、保存義務を終わらせない（FR-PRS-007, E7）。
- 保存義務が続く原本の所在の削除（`RemoveLocation`）は、`releaseBlockers` が空でない限り拒否する（`E-PRS-002 ObligationActive`）。

## 6.20.8. 税務調査向けの出力（FR-INS-*）

```haskell
data InspectionExport = InspectionExport
  { range :: DateRange, taxpayer :: Id 'KTaxpayer
  , rows :: [InspectionRow]                    -- 取引年月日・金額・取引先・証憑 ID・原本のファイル名・
                                               -- 原本のハッシュ・保存先・保存区分・対象期間
  , originals :: [(Id 'KArtifact, FilePath)]   -- 出力先での原本のパス（一覧の行と対応）
  , verification :: ExportVerification }       -- 出力した原本と保存している原本のハッシュの照合結果
```

- 出力は読み取り側（`Query.Compliance.InspectionExport`）で一覧を作り、Infrastructure が原本を保存先から取得して出力先に書き、ハッシュを照合する。照合に失敗した行は隠さず、失敗の理由を一覧と標準エラーに示す（FR-INS-004）。
- 一覧は CSV（UTF-8、列順固定）と、取引年月日・取引先ごとに整理した書面用のテキスト（PDF 化は利用者の環境に任せる）で出力する（FR-INS-001, FR-INS-002）。書面の出力が電子データの保存に代わらないことを出力物に記載する。
- 出力したことを `ExportedForInspection` の保存措置として記録する。
- 出力前に、対象範囲と機密情報（原本を含むこと）を表示し、確認を得る。
- 完全な出力（会計記録・税務上の判断・法定保存の評価・訂正の履歴・監査の証跡・要確認の項目を含む、FR-INS-005）は Phase 15 で実装した。最小版を置き換えず、`owl compliance export` の出力先に完全版の区画（`complete.json`）を足し、原本と合わせて一式にする。同じ区画だけを `owl export inspection`（JSON・テキスト）でも出せるが、その場合は原本を含めないことを欠落として明示する。判定には規則の版・出典・確認状態を添え、専門家の保証や税務当局の認定のように表現しない。

## 6.20.9. スキャナ保存（P1、Phase 14 で実装）

- スキャンの日時・入力者は取得情報が持ち、解像度・階調・色調・書類の大きさ・機器は `ScanInfo` として取得情報の拡張で持つ。令和6年1月1日以後は解像度等の情報の保存自体は要件ではないが、読み取り基準は残るため、評価のための事実として記録できる形にする。
- 電子取引データの要件で代用せず、重要書類／一般書類ごとの規則で評価する。一次資料（e-Gov 電子帳簿保存法施行規則、2026-12-19 確認）：重要書類は第2条第6項（入力期間、タイムスタンプ又は入力確認、訂正・削除履歴、帳簿との相互関連性、見読性、システム概要書等。読み取りは 25.4mm 当たり 200 ドット以上、赤・緑・青それぞれ 256 階調以上）、一般書類は第2条第7項の読替え（入力期間と相互関連性がなく、事務手続書類の備付けが前提。白から黒までの階調でよい）。下限値は規則のデータで持つ。
- 書類区分の対応付け（請求書・領収書・納品書・契約書など資金・物の流れに直結するものを重要書類、注文書を一般書類、その他は不明として要確認）は国税庁案内の例を広げた設計判断で、yu レビュー待ち。銀行明細・カード明細・支払通知・貸方／借方通知書を重要書類とした点を含む。
- 検索要件は検索索引の保存措置記録がある場合だけ満たす。ダウンロード要求対応による範囲検索・複合検索の緩和は未評価（残り）。
- 紙の原本を廃棄できるかは規則で明示的に評価し、OWL の判定だけで廃棄を勧めない（FR-SCN-002）。

## 6.20.10. コマンドとイベント

| コマンド | イベント | 内容 |
| --- | --- | --- |
| `ClassifyEvidence` | `EvidenceClassified` | 取得経路からの判定、または利用者の分類（変更は新しい記録） |
| `EstablishObligation` | `ObligationEstablished` | 保存義務と保存期間の計算結果（採用した規則の組で計算） |
| `RecalculateRetention` | `RetentionRecalculated` | 属性の訂正などによる再計算（以前の結果を残す） |
| `ReleaseObligation`（評価し直す日を取る） | `ObligationReleased` | その日に現在の規則で評価し直して期限を過ぎた場合だけ（`E-PRS-002 ObligationActive`）。理由と規則 |
| `RecordPreservation` | `PreservationRecorded` | 実施した保存措置（規程の証憑・所在が同じ証憑のものであること） |
| `DeclarePractice` | `PracticeDeclared` | 課税期間ごとの検索要件の扱いと、規則の前提への回答（利用者の申告） |
| `AssessCompliance`（置き換える評価を任意で指定） | `ComplianceAssessed` | 評価の記録（再評価は `complianceSupersedes` を持つ新しい記録） |
| `RecordInspectionExport`（Phase 4） | `InspectionExported` | 出力の範囲・照合結果（`ExportedForInspection` の措置を含む） |

`releaseBlockers` は、原本の削除（6.21・9.15）を止める理由（未分類・保存義務が未設定・続いている保存義務）を返す。所在の削除と例外的な削除は、これが空の場合だけ許す。

## 6.20.11. テスト観点

- 保存期間の起算日（翌年 3 月 15 日の翌日など、規則で定めたもの）と、書類の区分・申告の種類・仕入税額控除との関係による年数の違い。
- 期限後に削除が自動で起きない。保存義務が残る所在の削除を拒否する。
- 未分類・規則なし・前提の欠落・古い確認が `Compliant` にならない。
- 免除の前提が欠けると、出力機能があっても免除が成立しない。
- 出力した原本と一覧が一致し、不一致を隠さない。
