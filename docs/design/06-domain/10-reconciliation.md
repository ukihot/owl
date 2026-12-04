# 6.10. Reconciliation（照合）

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
