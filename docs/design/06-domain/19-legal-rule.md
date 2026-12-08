# 6.19. LegalRule（法令の規則）

保存期間、検索要件の免除条件、消費税の計算方式の適用条件、経過措置の割合など、法令に基づく判定に用いる値と条件を、版を持つ不変のデータ（LegalRuleSet）として持つ。判定の関数は規則を引数で受け取り、規則の値をコードに書かない（FR-RUL-001）。

## 6.19.1. 型

```haskell
data LegalRule = LegalRule                    -- 不変。改正は新しい版
  { ruleId :: RuleId                          -- 例：retention.individual.consumption-tax-documents
  , ruleVersion :: RuleVersion                -- 1 以上
  , appliesTo :: Applicability                -- 納税者の種類・書類の区分・取得経路（空の一覧は限定なし）
  , effective :: EffectivePeriod              -- 施行日・適用開始日・適用終了日（終了日を含む。なければ改正まで）
  , preconditions :: [Condition]
  , value :: RuleValue                        -- 期間・割合・金額の上限・起算日の規則など
  , requiredMeasures :: [MeasureKind]
  , exceptions :: [Exception]
  , evaluator :: EvaluatorVersion             -- 評価に用いる関数の版
  , source :: Source
  , review :: ReviewStatus }

data RuleValue
  = RetentionPeriod StartRule Years           -- 起算日の規則と年数
  | Percentage Rational
  | AmountCap Money
  | Threshold Money                           -- 基準期間の売上高の上限など
  | Flag Bool

data Source = Source                          -- 出典（FR-RUL-002 の残りの 3 項目は規則の effective と ruleVersion）
  { authority :: Text, title :: Text, url :: Text
  , publishedOn :: Day, provision :: Text
  , verifiedOn :: Maybe Day }                 -- 下書きは未確認でよい

data ReviewStatus = Draft | PrimarySourceChecked | ProfessionalReviewed Text Day   -- レビューした者と日

data RuleSet = RuleSet { setVersion :: RuleSetVersion, rules :: [LegalRule] }   -- mkRuleSet で検査してから作る
data LegalRuleRef = LegalRuleRef RuleId RuleVersion ReviewStatus   -- 判定に記録する参照（Evidence から循環なく参照できるよう LegalRule.Ref に置く）
```

- 規則の検査（`validateRule`・`mkRuleSet`）は違反を集めて返す：出典の空欄、一次資料でない URL（`https` で、国税庁・e-Gov 法令検索・財務省の決まったホストだけ）、`PrimarySourceChecked` 以上で確認日がない、レビューした者が空、適用期間の逆転、値の範囲外（割合は 0 以上 1 以下、金額は負でない）、組の中の同じ規則と版の重複。
- `RuleId` は小文字の英数字・`-`・`.` だけで、`.` で始まらず終わらず、`..` を含まない。

- 規則は帳簿の外の版付きのデータ（`rules/<jurisdiction>/<rule-id>@<version>.toml`）として OWL に同梱し、採用した規則の内容の写しを `RuleSetAdopted` イベントで正本に記録する。同梱のデータが更新されても、正本に記録した版で過去の判定を再現できる（FR-RUL-005）。同梱するデータは、それを使う判定（6.18・6.20）と一緒に一次資料で確かめて登録する。
- 採用は帳簿全体の集約（`LegalRuleState`：採用した組と、`(RuleId, RuleVersion)` から規則を引く索引）への `AdoptRuleSet` で行う。同じ組の版の二度目の採用（`RuleSetAlreadyAdopted`）と、採用済みの規則の版を別の内容で含む組（`RuleVersionChanged`。改正は新しい版にする）を拒否する。採用済みの組は変わらない。ユースケースは `Owl.Application.Command.LegalRule.AdoptRuleSet`。
- 規則の値は一次資料で確認したものだけを `PrimarySourceChecked` で登録する。解説記事だけを根拠にしない（FR-RUL-002）。
- `ProfessionalReviewed` は、実在の専門家のレビューを記録した場合に限る。AI のレビューや開発者の判断では設定できない（データの検査で、レビューした者が空でないことを確かめる。FR-RUL-003）。

## 6.19.2. 規則の選択

```haskell
selectRule :: RuleSet -> RuleId -> Subject -> Day -> Either RuleGap LegalRule
data Subject = Subject { subjectTaxpayer :: Maybe TaxpayerType, subjectDocument :: Maybe DocumentKind, subjectAcquisition :: Maybe AcquisitionMethod }
data RuleGap = NoRuleFor RuleId Day | AmbiguousRules RuleId [RuleVersion] | DraftOnly LegalRuleRef
```

- 対象を限定した規則は、判定の対象の属性が分かっていて、その一覧に含まれるときだけ当てはまる。属性が分からなければ当てはめない（不確かなものを適合にしない）。
- 確認済みの版が下書きと重なるときは確認済みの版を選ぶ。

- 評価の対象となる日（課税期間の開始日・取引日など。規則ごとに定める）で適用期間が合う版を選ぶ。
- 規則が見つからない・複数の版が重なる・下書きしかない場合は `RuleGap` を返し、判定は `NeedsReview` になる（FR-RUL-003）。

## 6.19.3. 判定の表示

すべての判定結果（`ComplianceAssessment`・`RetentionResult`・`MethodEligibility`・`TaxAssessment`）は、使用した `LegalRuleRef` を持つ。表示層は確認状態から次の表示を必ず付ける（FR-RUL-006）。

| 確認状態 | 表示 |
| --- | --- |
| `Draft` | 「規則が下書き・専門家のレビュー前」（判定は `NeedsReview`） |
| `PrimarySourceChecked` | 「一次資料の確認済み・専門家のレビュー前」 |
| `ProfessionalReviewed` | 「専門家のレビュー済み（レビューした者・日）」 |

適合（`Compliant`）の判定でも表示を省略しない。判定を専門家の保証や税務当局の認定のように表現しない。

判定を表示する画面は、`Owl.Interface.Presenter.LegalRule.Review` の `presentRuleBasis`（規則と版・確認状態の行）を通して規則を示し、確認状態を省略できないようにする。文言は `Owl.Interface.Catalog.LegalRule.Review`。

## 6.19.4. 規則の改正と再評価

- 改正は新しい版の追加であり、既存の版を変更しない（FR-RUL-004）。
- 規則を追加しても過去の判定は変わらない。再評価は利用者の操作（`owl compliance reassess`）で新しい判定として記録し、元の判定との関係を残す。

## 6.19.5. テスト観点

- 施行日の前日・当日、経過措置の各段階の開始日・終了日で、選ばれる版が切り替わる。
- 新しい版を追加しても、過去の判定の再現結果が変わらない。
- 下書き・規則なし・版の重複で `NeedsReview` になる。
- `PrimarySourceChecked` の規則による適合の表示に「専門家のレビュー前」が付く。
