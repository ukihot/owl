# 6.30. Withholding と申告後の事象（源泉徴収・訂正申告・更正）

給与計算は対象外のまま、帳簿側の源泉徴収の記録と申告後の事象を扱う設計。要件は 8.29（FR-WHT-*、FR-AMD-*）。税率・対象・期限の具体値は規則データ（6.19）で扱い、コードに固定しない（DEC-017、DEC-032）。

## 6.30.1. 置き場所

- 源泉徴収は Tax（6.16）の子概念とし、徴収の記録は支払の Fact（6.5）と参照で結ぶ。徴収額の負債は未消込明細（6.10）として管理し、納付で消し込む。
- 申告の記録は Tax の集約に置き、報告版（6.12）と帳簿の時点への参照を持つ。訂正申告・更正は元の申告への参照を持つ新しい記録とし、元の記録は書き換えない。
- 納付期限・申告期限は Deadline（6.27）の規則として供給し、特例の適用は納税者の属性（6.18）と規則データで評価する。

## 6.30.2. 型（案）

```haskell
data Withholding = Withholding
  { withholdingId :: Id 'KWithholding
  , withholdingPayment :: FactId        -- 支払の経済的事実
  , withholdingCounterparty :: CounterpartyId
  , withholdingGross :: Money           -- 支払額
  , withholdingAmount :: Money          -- 徴収額
  , withholdingRule :: LegalRuleRef     -- 根拠の規則と版
  , withholdingState :: Withheld | Remitted Day | Overdue
  }

data TaxReturn = TaxReturn
  { returnId :: Id 'KTaxReturn
  , returnKind :: Text                  -- 申告の種類（規則データ側の識別子）
  , returnPeriod :: TaxPeriodId
  , returnFiledOn :: Day
  , returnReport :: Maybe ReportVersionId
  , returnAmends :: Maybe (Id 'KTaxReturn)  -- 訂正・更正の場合は元の申告
  , returnReason :: Maybe Text
  }
```

## 6.30.3. 不変条件（案）

| ID | 不変条件 |
| --- | --- |
| WH1 | 徴収額は支払額以下。差引支払額は支払額から徴収額を引いた額と一致する |
| WH2 | 納付による消込の合計は徴収額を超えない |
| WH3 | 訂正・更正の記録は元の申告を参照し、対象期間は元の申告と一致する |
| WH4 | 帳簿と申告の差異の記録は、帳簿側の訂正イベントとは別の記録として残る |

## 6.30.4. テスト観点

- 徴収から納付・消込までの残高導出と、期限超過の検出。
- 特例の適用有無で納付期限の導出が切り替わること（規則データの差し替えで再現できること）。
- 訂正申告の記録後も元の申告の記録が変わらないこと。
- 相手方ごとの年間集計が元帳と一致すること。
