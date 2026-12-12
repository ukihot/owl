# 6.27. Deadline（期限エンジン）

申告・納付・届出・契約更新などの期限を、帳簿の状態（納税者の課税期間ごとの属性と契約台帳）から根拠付きで導出する読み取り専用のドメイン。要件は 8.26（FR-DLN-*）。

## 6.27.1. 方針

- 法令上の期限日はコードに書かない。期限の規則は `DeadlineRule` というデータとして入力され、このモジュールは「規則 × 属性 → 期限」の導出だけを行う。将来は LegalRule（6.19）の規則データから供給する。
- 個人事業者でも法人でも同じ導出を使う。対象の絞り込み（納税者の種類・消費税の課税状態）は規則側が持つ。
- すべての期限は根拠（`DeadlineSource`：規則の識別子と課税期間、または契約）を持つ。「なぜ自分が対象か」を説明できることが目的。

## 6.27.2. 型

```haskell
data DeadlineCategory = TaxFiling | TaxPayment | Notification
                      | ContractNotice | ContractPayment | OtherDeadline

data DueOffset = MonthsAfterPeriodEnd Int    -- 期間末日の n か月後の月の末日
               | DaysAfterPeriodEnd Int      -- 期間末日の n 日後
               | MonthsAfterPeriodStart Int  -- 期間開始日の n か月後の月の末日

data DeadlineRule = DeadlineRule
  { ruleKey :: Text, ruleTitle :: Text, ruleCategory :: DeadlineCategory
  , ruleTaxpayers :: [TaxpayerType]                    -- 空なら限定しない
  , ruleConsumptionTax :: Maybe ConsumptionTaxStatus
  , ruleOffset :: DueOffset
  , ruleUseFilingExtension :: Bool }                   -- 申告期限の延長を加えるか

data Deadline = Deadline
  { deadlineDueOn :: Day, deadlineTitle :: Text, deadlineCategory :: DeadlineCategory
  , deadlineSource :: DeadlineSource, deadlineAmount :: Maybe Money }
```

## 6.27.3. 導出

- `deriveTaxDeadlines`：規則と課税期間ごとの属性から。申告期限の延長月数（`profileFilingExtension`）は規則が指定した場合だけ加える。
- `deriveContractDeadlines`：契約台帳から解約・更新の申出期限と支払予定日。解約済みの契約からは導出しない。
- `deriveDeadlines` / `Query.DeadlineView.upcomingDeadlines`：合わせて期限日の順に返す。
- 不正な規則データ（空の識別子・題名、負のずらし）は導出に使わない（`validateRule`）。

## 6.27.4. 残り

- 規則データの同梱（`rules/jp` への期限規則の追加と LegalRule からの供給）。
- 休日・祝日による期限の繰り延べ（国税通則法 10 条等）の扱い。
- TUI/CLI の入口（`owl deadlines`）と通知。
- 期限の完了記録（申告・納付を済ませたことの記録と消し込み）。
