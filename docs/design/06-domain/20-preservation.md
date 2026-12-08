# 6.20. Preservation（法定保存）

法定保存では、保存すべきこと（保存義務）、実際に行ったこと（保存措置）、ファイルの所在（6.21）を分けて持つ。評価は規則（6.19）と納税者の属性（6.18）から純粋関数で行い、結果と根拠を記録する（FR-PRS-*、FR-ETX-*、FR-RET-*、FR-INS-*、FR-SCN-*）。

## 6.20.1. 集約

```haskell
data PreservationObligation = PreservationObligation   -- 集約ルート
  { obligationId :: Id 'KObligation
  , taxpayer :: Id 'KTaxpayer, evidence :: Id 'KEvidence
  , profile :: PreservationProfile
  , legalBasis :: LegalRuleRef
  , applicable :: DateRange
  , retention :: RetentionResult               -- 6.20.5
  , requiredMeasures :: [MeasureKind]
  , status :: Active | Released Reason LegalRuleRef | Superseded (Id 'KObligation) Reason }

data PreservationProfile
  = ElectronicTransactionPreservation | ScannerPreservation | ElectronicBookPreservation
  | TaxDocumentPreservation | NonStatutoryReference | PendingClassification

data PreservationRecord = PreservationRecord           -- 実施した保存措置（追記のみ）
  { recordId :: Id 'KPreservationRecord
  , evidence :: Id 'KEvidence, obligation :: Maybe (Id 'KObligation)
  , measure :: MeasureKind, performedAt :: UTCTime, performedBy :: Actor
  , detail :: Text, location :: Maybe (Id 'KLocation) }

data MeasureKind
  = OriginalCaptured | OriginalStored | IntegrityVerified | StorageRetentionConfigured
  | AccessTested | BackupVerified | SearchIndexBuilt | CorrectionRecorded
  | DeletionPrevented | ExportedForInspection
  | TamperPrevention TamperMeasure                     -- 6.20.3

data ComplianceAssessment = ComplianceAssessment       -- 評価の記録（追記のみ）
  { assessmentId :: Id 'KCompliance
  , scope :: EvidenceScope | PeriodScope TaxPeriodId
  , result :: ComplianceResult
  , rules :: [LegalRuleRef]                                 -- 版と確認状態
  , satisfied, unsatisfied :: [Requirement]
  , evidence :: [Id 'KEvidence], locations :: [Id 'KLocation]
  , verifications :: [Id 'KVerification]
  , assumptions :: [Text], warnings :: [Text]
  , evaluatedAt :: UTCTime
  , supersedes :: Maybe (Id 'KCompliance) }

data ComplianceResult = Compliant | PartiallyCompliant | NonCompliant | NotApplicable | NeedsReview | NotEvaluated
```

一つの証憑に複数の保存義務を関連付けられる。保存期間は義務ごとに持ち、証憑には最も長いものを導出して示す（FR-RET-003）。

## 6.20.2. 保存区分の判定

```haskell
classify :: RuleSet -> PeriodProfile -> Evidence -> Either NeedsClassification [PreservationProfile]
```

- 取得経路・書類の種類・納税者の属性から規則で決める。拡張子やメディアタイプだけで決めない。
- 決められなければ `PendingClassification` とし、利用者の分類を求める。利用者の分類の変更は履歴に残す。

## 6.20.3. 電子取引データ（FR-ETX-*）

```haskell
data TamperMeasure
  = ProcessingRegulation Text        -- 訂正・削除の防止に関する事務処理規程（規程の証憑を参照）
  | Timestamp Text                   -- タイムスタンプ
  | CorrectionHistorySystem Text     -- 訂正・削除の履歴を確認できるシステム
  | OtherMeasure Text

data SearchArrangement               -- 検索要件の扱い（FR-ETX-004）
  = SearchFunction                   -- 取引年月日・金額・取引先で検索できる
  | SalesThresholdExemption Money LegalRuleRef           -- 基準期間の売上高による免除（金額と規則）
  | OrganizedPaperOutput LegalRuleRef                    -- 整理した書面を提示・提出する方法
  | DownloadOnRequest LegalRuleRef                       -- ダウンロードの求めに応じる方法
  | OtherException Text LegalRuleRef
```

- 電子取引データは電子データのまま保存する。紙への出力だけを保存措置としない。
- 真実性の確保は、採用した `TamperMeasure` と業務の運用（利用者の申告）を合わせて評価する。OWL の追記型の記録とハッシュの一致だけで満たしたとしない（FR-ETX-002）。
- 検索要件は、採用した `SearchArrangement` の前提（基準期間の売上高・ダウンロードの求めに応じる体制・整理した書面の出力）を規則で評価する。OWL に出力機能があることだけで免除を成立とはしない。前提を判断できなければ `NeedsReview`。
- 検索は確認済みの記載事項（6.3.2）で行う（読み取り側の `EvidenceSearchView`、9.13 の索引）。原本を取得できない場合は、検索できることだけを根拠に要件を満たしたとしない。
- 検索条件の取引先は Counterparty ID に解決して照合する。書類から確認した相手方の原文（`counterpartyName`）は検索結果に別項目として示し、マスタ参照と原文を混同しない（FR-MST-004）。

## 6.20.4. 評価

```haskell
assessCompliance
  :: RuleSet -> Taxpayer -> Evidence -> [PreservationObligation] -> [PreservationRecord]
  -> [LocationView] -> UTCTime -> ComplianceAssessment
```

| 条件 | 結果 |
| --- | --- |
| 規則が下書き・見つからない、前提の値が欠ける、利用者の申告が必要な条件が未回答 | `NeedsReview` |
| 保存区分が未分類 | `NeedsReview` |
| 必要な保存措置の一部だけを実施 | `PartiallyCompliant` |
| 原本の所在が `Missing`・`Corrupted`、または必要な措置が未実施 | `NonCompliant` |
| 原本の最終確認が古い（規則で定める期間を超える）、または確認していない | `NeedsReview`（「確認日時」を表示） |
| すべての要件を確認できた | `Compliant`（規則の確認状態を必ず添える） |

- 保存先が存在すること、ハッシュが一致すること、同期が完了したこと、過去に確認できたことだけでは `Compliant` にしない（FR-PRS-005）。
- 評価は記録として追記する。規則の改正で過去の評価を書き換えない（6.19.4）。
- 表示では、満たした要件と満たしていない要件を具体的に示し、利用者の設定・運用・保存先の構成に依存する要件を明示する。評価は税務当局の認定ではないことを表示する（FR-PRS-006）。

## 6.20.5. 保存期間

```haskell
data RetentionInput = RetentionInput
  { taxpayerType :: TaxpayerType, filing :: Filing, documentCategory :: DocumentCategory
  , acquiredOn :: Maybe Day, createdOn :: Maybe Day
  , fiscalYear :: FiscalYearId, taxPeriod :: TaxPeriodId
  , filingStatus :: FilingStatus, consumptionTax :: ConsumptionTaxStatus
  , deductionClaimed :: Maybe Bool }

data RetentionResult = RetentionResult
  { retentionStart :: Day, retentionUntil :: Day
  , basis :: LegalRuleRef, status :: RetentionStatus }
data RetentionStatus = Retaining | Expired Day | NeedsReviewRetention Text

calculateRetention :: RuleSet -> RetentionInput -> RetentionResult
```

- 起算日と年数は規則（`RetentionPeriod StartRule Years`）で決める。登録日からの固定年数で計算しない（FR-RET-001）。
- 複数の保存義務があれば最も長いものを考慮する（FR-RET-003）。
- 属性の訂正などで期間が変わる場合は、新しい計算結果として記録し、以前の結果との関係を残す（FR-RET-005）。

## 6.20.6. 保存期限後の扱い

- 期限を過ぎても自動で削除しない。`Expired` は「削除できるかもしれない」ことを示すだけである（FR-RET-004）。
- 削除の判定（`canRelease`）と、実際の削除（例外的な削除、9.15）を分ける。`canRelease` は、すべての保存義務を現在の規則で評価し直し、どれも有効でない場合だけ許す。
- 保存義務の解除（`Released`）は理由と規則の参照を持つ。

## 6.20.7. 訂正と保存義務

- 証憑の訂正・取下げ・関連付けの解除・Waiver の宣言は、保存義務を終わらせない（FR-PRS-007, E7）。
- 保存義務が続く原本の所在の削除（`RemoveLocation`）は、`canRelease` を通らない限り拒否する（`E-PRS-002 ObligationActive`）。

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
- 完全な出力（会計記録・判定・訂正の履歴・監査の証跡を含む、FR-INS-005）は P1 で、同じ型に区画を足して実現する。

## 6.20.9. スキャナ保存（P1）

- スキャンの日時・入力者・方法・解像度などを `OriginalArtifact` の取得情報の拡張として持つ。
- 電子取引データの要件で代用せず、`ScannerPreservation` の規則で評価する。
- 紙の原本を廃棄できるかは規則で明示的に評価し、OWL の判定だけで廃棄を勧めない（FR-SCN-002）。

## 6.20.10. コマンドとイベント

| コマンド | イベント | 内容 |
| --- | --- | --- |
| `ClassifyEvidence` | `EvidenceClassified` | 保存区分の判定・利用者の分類（変更は新しい記録） |
| `EstablishObligation` | `ObligationEstablished` | 保存義務と保存期間の計算結果 |
| `RecalculateRetention` | `RetentionRecalculated` | 属性の訂正などによる再計算（以前の結果との関係） |
| `ReleaseObligation` | `ObligationReleased` | `canRelease` を通った場合だけ。理由と規則 |
| `RecordPreservation` | `PreservationRecorded` | 実施した保存措置 |
| `DeclareSearchArrangement` | `SearchArrangementDeclared` | 検索要件の扱いとその前提（利用者の申告） |
| `AssessCompliance` / `ReassessCompliance` | `ComplianceAssessed` | 評価の記録（再評価は `supersedes` を持つ新しい記録） |
| `RecordInspectionExport` | `InspectionExported` | 出力の範囲・照合結果（`ExportedForInspection` の措置を含む） |

## 6.20.11. テスト観点

- 保存期間の起算日（翌年 3 月 15 日の翌日など、規則で定めたもの）と、書類の区分・申告の種類・仕入税額控除との関係による年数の違い。
- 期限後に削除が自動で起きない。保存義務が残る所在の削除を拒否する。
- 未分類・規則なし・前提の欠落・古い確認が `Compliant` にならない。
- 免除の前提が欠けると、出力機能があっても免除が成立しない。
- 出力した原本と一覧が一致し、不一致を隠さない。
