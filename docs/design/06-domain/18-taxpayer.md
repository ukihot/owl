# 6.18. Taxpayer（納税者）

納税者（Taxpayer）は、法令上の保存義務と納税義務を負う主体である。組織（Organization、鍵と構成員の単位、6.22）、帳簿（Book）、端末（Peer）、利用者（Actor）とは別の概念とする。個人事業主が複数の端末を使っても、納税者は一つである（FR-TXP-001）。

## 6.18.1. Taxpayer 集約

```haskell
data Taxpayer = Taxpayer                      -- 集約ルート。構成子は非公開
  { taxpayerId :: Id 'KTaxpayer
  , legalName :: Text, businessName :: Maybe Text
  , jurisdiction :: Jurisdiction              -- 初期は JP
  , profiles :: [PeriodProfile]               -- 課税期間ごとの属性。期間が重ならない
  , methods :: [TaxPeriodMethod] }            -- 課税期間ごとの消費税の計算方式の履歴

data PeriodProfile = PeriodProfile            -- 子
  { taxPeriod :: TaxPeriodId                  -- 例：TP2027（個人事業者は暦年）
  , range :: DateRange
  , taxpayerType :: IndividualBusiness | Corporation
  , filing :: BlueReturn | WhiteReturn
  , consumptionTax :: TaxableBusiness | ExemptBusiness
  , invoiceRegistration :: Registered Text Day | NotRegistered   -- 登録番号と登録日
  , fiscalPeriod :: FiscalYearId
  , rules :: RuleSetVersion                   -- 適用した規則の版（6.19）
  , recordedBy :: Actor
  , supersededBy :: Maybe (Reason, PeriodProfile) }   -- 訂正は新しい属性として記録する

data ConsumptionTaxMethod
  = GeneralTaxation | SimplifiedTaxation | SpecialTwoTenths | SpecialThreeTenths

data TaxPeriodMethod = TaxPeriodMethod        -- 子
  { taxPeriod :: TaxPeriodId
  , selected :: ConsumptionTaxMethod          -- 利用者が採用した方式
  , eligibility :: MethodEligibility          -- 制度上適用できたかの評価（6.18.2）
  , appliedOn :: Maybe Day                    -- 申告で適用した日
  , electionEvidence :: Maybe (Id 'KEvidence) -- 届出書等
  , recordedBy :: Actor }
```

`ConsumptionTaxMethod` は内部モデル上の分類であり、適用できることを表さない。

## 6.18.2. 計算方式の適用可否の評価

```haskell
assessMethod :: RuleSet -> PeriodProfile -> [PeriodProfile] -> ConsumptionTaxMethod -> MethodEligibility
data MethodEligibility
  = Eligible LegalRuleRef [Condition]              -- 満たした条件と規則
  | NotEligible LegalRuleRef [Condition]           -- 満たさない条件
  | NeedsReview LegalRuleRef [Text]                -- 判断できない条件（基準期間の売上高が未登録等）
```

- 規則（6.19）の適用期間・対象者・条件で評価する。インボイスの登録だけを根拠に特例を適用可とはしない（FR-TXP-004）。
- 基準期間の課税売上高など、判定に必要な値は `PeriodProfile` の履歴と、帳簿から導出した値を入力とする。入力が欠ければ `NeedsReview`。

## 6.18.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| TP1 | 同じ納税者の課税期間の属性の期間は重ならない | FR-TXP-002 |
| TP2 | 属性の変更・訂正は新しい記録として追加し、以前の属性を上書きしない | FR-TXP-002 |
| TP3 | 判定は対象の課税期間の属性で行う。現在の属性を過去の課税期間に当てはめる経路を作らない（照会関数は課税期間を必須の引数に取る） | FR-TXP-002 |
| TP4 | 計算方式の記録には、採用した方式と適用可否の評価の両方を持つ | FR-TXP-003 |
| TP5 | 過去の課税期間の評価を、その評価で用いた規則の版で再現できる | FR-TXP-005 |

## 6.18.4. コマンドとイベント

| コマンド | イベント |
| --- | --- |
| `RegisterTaxpayer` | `TaxpayerRegistered` |
| `RecordPeriodProfile` / `CorrectPeriodProfile` | `PeriodProfileRecorded` / `PeriodProfileCorrected` |
| `SelectConsumptionTaxMethod` | `ConsumptionTaxMethodSelected`（評価の結果を含む） |

## 6.18.5. テスト観点

- 2割特例・3割特例の適用期間の境界（各年の前日・当日）で、評価が切り替わる。
- 個人事業者以外・基準期間の課税売上高が条件を超える場合に `NotEligible`、値がない場合に `NeedsReview`。
- 属性を訂正しても、過去の評価の記録は変わらない。
