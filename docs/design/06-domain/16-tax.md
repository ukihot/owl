# 6.16. Tax（税務）

税務は財務会計から分離した独立のコンテキストとし、Fact・Decision・Ledger・Evidence・Taxpayer を読み取るのみで、Ledger に書き込まない（FR-TAX-001, FR-TAX-006）。法定保存（6.20）とも分ける。

| 範囲 | 優先度 |
| --- | --- |
| 財務会計との分離、追跡、国・地域と税制の適用期間、判定の再現（FR-TAX-001〜004, 008, 014） | P0 |
| 適格請求書発行事業者の登録状況、記載事項、仕入税額控除、経過措置（FR-TAX-010〜013） | P1 |
| 税務上の評価・税務調整・独立した税務計算（FR-TAX-005〜007） | P2 |

## 6.16.1. TaxAssessment 集約

```haskell
data TaxAssessment = TaxAssessment            -- 集約ルート。構成子は非公開
  { assessmentId :: Id 'KTaxAssessment
  , taxpayer :: Id 'KTaxpayer, taxPeriod :: TaxPeriodId
  , subject :: EntityRef                      -- 対象の取引（事実・仕訳）
  , evidence :: [Id 'KEvidence]
  , category :: TaxCategory                   -- 課税・非課税・不課税・免税等
  , rate :: Maybe TaxRate, taxAmount :: Maybe Money
  , deduction :: DeductionEligibility         -- Eligible Money | Partially Rational Money | NotEligible | NeedsReview Text
  , rule :: LegalRuleRef                      -- 適用した規則と版（6.19）
  , calculation :: Calculation                -- 計算の根拠（丸め前の値を含む）
  , warnings :: [Text]
  , evaluatedAt :: UTCTime
  , status :: Current | Superseded (Id 'KTaxAssessment) Reason }
```

- 判定は「当時の納税者の属性（6.18）」と「評価時点で適用される規則の版（6.19）」で行い、結果に規則の確認状態を含める（FR-RUL-006）。
- 現在の法令や属性で過去の判定を上書きしない。再評価は新しい判定として記録し、`Superseded` で元の判定と関係付ける（FR-TAX-014）。
- 税務上の判定を会計上の仕訳と混同しない。判定は仕訳を生成しない。

## 6.16.2. 適格請求書発行事業者の登録状況（P1）

```haskell
data RegistrationCheck = RegistrationCheck
  { registrationNumber :: Text
  , formatValid :: Bool                       -- 形式の検証
  , status :: Registered Day (Maybe Day) | NotRegistered | Unknown   -- 公的情報で確認した登録期間
  , checkedAt :: UTCTime, source :: Text }    -- 確認日時と参照元
```

- 形式の検証と、登録事業者としての実在・有効性の確認を区別する（FR-TAX-010）。
- 取引時点の登録状況を用いる。確認できない場合は `NeedsReview`。

## 6.16.3. 仕入税額控除と経過措置（P1）

- 適格請求書発行事業者以外からの課税仕入れの控除割合・適用期間・控除対象の上限は、規則（6.19）のデータとして持ち、コードに固定値として書かない（FR-TAX-013）。
- 計算は `Rational` で行い、丸めは一度だけ行う（5.1）。

## 6.16.4. コマンドとイベント

| コマンド | イベント |
| --- | --- |
| `AssessTax` | `TaxAssessed`（判定・規則の版・計算の根拠） |
| `ReassessTax` | `TaxReassessed`（新しい判定と、元の判定との関係） |
| `CheckRegistration`（P1） | `RegistrationChecked`（確認日時と参照元） |

## 6.16.5. テスト観点

- 施行日の前日・当日・経過措置の各段階の開始日と終了日で、適用される規則の版と割合が切り替わる。
- 新しい規則の版を追加しても、過去の判定が変わらない。
- 判断できない条件が `Eligible` にならない（`NeedsReview`）。
- 判定が仕訳を生成しない。
