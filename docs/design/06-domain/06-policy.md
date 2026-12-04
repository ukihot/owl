# 6.6. Policy（会計方針）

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
