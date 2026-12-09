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

data MethodSelection = MethodSelection        -- 利用者の選択（SelectConsumptionTaxMethod）
  { selectedMethod :: ConsumptionTaxMethod
  , selectionAnswers :: Map Condition Bool    -- 規則の前提への回答（届出・申告書への付記など）
  , selectionAppliedOn :: Maybe Day           -- 申告で適用した日
  , selectionElection :: Maybe (Id 'KEvidence) }   -- 届出書等

data TaxPeriodMethod = TaxPeriodMethod        -- 子
  { methodPeriod :: TaxPeriodId
  , methodSelection :: MethodSelection        -- 利用者が採用した方式
  , methodEligibility :: MethodEligibility    -- 制度上適用できたかの評価（6.18.2）
  , methodRules :: RuleSetVersion }           -- 評価に使った規則の組の版
```

`ConsumptionTaxMethod` は内部モデル上の分類であり、適用できることを表さない。

## 6.18.2. 計算方式の適用可否の評価

```haskell
assessMethod :: RuleSet -> PeriodProfile -> Map Condition Bool -> ConsumptionTaxMethod -> MethodEligibility
data MethodEligibility
  = Eligible [LegalRuleRef] [Condition]            -- 満たした条件と規則
  | NotEligible [LegalRuleRef] [Unmet]             -- 免税事業者・未登録・基準期間の売上高の超過・前提の不成立・適用期間外・対象外
  | MethodNeedsReview [LegalRuleRef] [Unresolved]  -- 規則を選べない・基準期間の売上高が未登録・前提が未回答
```

| 方式 | 評価する規則 |
| --- | --- |
| `GeneralTaxation` | なし（課税事業者なら適用可） |
| `SimplifiedTaxation` | `consumption-tax.simplified.base-sales-limit`（基準期間の課税売上高 5,000 万円以下と届出） |
| `SpecialTwoTenths` | `consumption-tax.special-two-tenths`（課税期間の適用期間と前提）・インボイスの登録・`consumption-tax.small-business.base-sales-limit`（登録がなければ免税事業者だったこと） |
| `SpecialThreeTenths` | `consumption-tax.special-three-tenths`（個人事業者のみ。申告書への付記）・登録・同上 |

- 規則は課税期間と重なる適用期間の版を選ぶ。確認済みの規則があるのに選べないなら、適用期間外か対象外として `NotEligible` とし、規則が一つもなければ `MethodNeedsReview` とする。
- 満たさない条件が一つでもあれば `NotEligible`、そうでなく判断できない条件があれば `MethodNeedsReview`。
- 境界の日（2割特例の終了日・3割特例の開始日など）は規則のデータから読み、コードに書かない。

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
