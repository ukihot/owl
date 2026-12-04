# 6.2. Period（会計年度・会計期間）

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
