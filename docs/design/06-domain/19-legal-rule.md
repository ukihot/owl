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

data ReviewStatus = Draft | PrimarySourceChecked   -- 規則のデータの確かさ（利用者の業務の手順ではない）

data RuleSet = RuleSet { setVersion :: RuleSetVersion, rules :: [LegalRule] }   -- mkRuleSet で検査してから作る
data LegalRuleRef = LegalRuleRef RuleId RuleVersion ReviewStatus   -- 判定に記録する参照（Evidence から循環なく参照できるよう LegalRule.Ref に置く）
```

- 規則の検査（`validateRule`・`mkRuleSet`）は違反を集めて返す：出典の空欄、一次資料でない URL（`https` で、国税庁・e-Gov 法令検索・財務省の決まったホストだけ）、`PrimarySourceChecked` 以上で確認日がない、レビューした者が空、適用期間の逆転、値の範囲外（割合は 0 以上 1 以下、金額は負でない）、組の中の同じ規則と版の重複。
- `RuleId` は小文字の英数字・`-`・`.` だけで、`.` で始まらず終わらず、`..` を含まない。

- 規則は帳簿の外の版付きのデータ（`rules/<jurisdiction>/<rule-id>@<version>.toml`）として OWL に同梱し、採用した規則の内容の写しを `RuleSetAdopted` イベントで正本に記録する。同梱のデータが更新されても、正本に記録した版で過去の判定を再現できる（FR-RUL-005）。同梱するデータは、それを使う判定（6.18・6.20）と一緒に一次資料で確かめて登録する。
- 同梱のデータの読込は `Infrastructure.RuleData.loadRuleSet`（ディレクトリの `rule-set.toml` が組の版、その他の `*.toml` が 1 ファイル 1 規則）。ファイル名は `<id>@<version>.toml` と内容の一致を検査し、知らないキー・型の違い・解析の警告は読込の失敗（`RuleDataError`）とする。最後に `mkRuleSet` の検査を通す。日付は TOML の日付で、割合は 10 進の文字列（`"0.8"`）で書き、浮動小数を経ずに `Rational` にする。

```toml
id = "retention.corporation.books-documents"
version = 1
review = "primary-source-checked"          # または "draft"（確認日がなくてよい）
evaluator = 1
preconditions = []                          # 利用者の回答を求める条件（省略すると空）

[applies-to]
taxpayers = ["corporation"]                 # "individual"・"corporation"。空なら限定なし
# documents = ["invoice", "receipt"]       # 書類の種類（6.3。自由記述の種類は対象にできない）。省略・空なら限定なし
# acquisitions = ["e-invoice"]             # 取得経路（6.3）。省略・空なら限定なし

[effective]
enacted-on = 1965-03-31
applies-from = 2024-01-01
# applies-until = 2028-12-31              # なければ改正まで

[value]
kind = "retention"                          # retention・percentage（rate = "0.8"）・threshold／amount-cap（yen）・flag
years = 7
start = { kind = "months-after-period-end", basis = "business-year", months = 2, filing-extension = true }
# 個人：start = { kind = "day-after-in-next-year", month = 3, day = 15 }

[source]
authority = "e-Gov 法令検索（デジタル庁）"
title = "法人税法施行規則（昭和四十年大蔵省令第十二号）"
url = "https://laws.e-gov.go.jp/law/340M50000040012"
published-on = 1965-03-31
provision = "第59条第1項"
verified-on = 2026-12-09
```

- 同梱する規則（`rules/jp`、組の版 `jp-2026.15`。Phase 14 でスキャナ保存・仕入税額控除・特定電磁的記録等の規則を追加）は、2024-01-01 以降の判定に使う版から登録する（それより前の期間は規則がなく `RuleGap` になる）：

| 規則 | 値 | 出典 |
| --- | --- | --- |
| `retention.individual.blue.*`・`retention.individual.white.*` | 帳簿・決算関係書類・現金預金取引等関係書類 7 年、その他 5 年（白色は法定帳簿 7 年、その他 5 年）。起算は翌年 3 月 15 日の翌日 | 所得税法施行規則 63 条・102 条 |
| `retention.corporation.books-documents` | 7 年。事業年度の末日の翌日から 2 か月（延長の月数を加える） | 法人税法施行規則 59 条 |
| `retention.corporation.loss-year` | 欠損金の年度は 10 年（2018-04-01 以後に開始する事業年度） | 国税庁タックスアンサー 5930・法人税法施行規則 26 条の 3 |
| `retention.consumption-tax.input-credit` | 7 年。課税期間の末日の翌日から 2 か月 | 消費税法施行令 50 条 1 項 |
| `etx.preservation` | 電子取引データの保存（前提：見読性・システム概要書） | 電子帳簿保存法施行規則 4 条 |
| `etx.search-exemption.sales-limit` | v1 1,000 万円（2023 年まで、下書き）・v2 5,000 万円（2024 年から。前提：ダウンロードの求め） | 同 4 条 1 項 |
| `etx.search-exemption.organized-output` | 整理した書面とダウンロードの求め | 同 4 条 1 項 |
| `etx.grace-measure` | 相当の理由・ダウンロードの求め・書面の提示 | 同 4 条 3 項 |
| `consumption-tax.simplified.base-sales-limit` | 5,000 万円（前提：届出） | 国税庁タックスアンサー 6505 |
| `consumption-tax.small-business.base-sales-limit` | 1,000 万円 | 国税庁タックスアンサー 6501 |
| `consumption-tax.special-two-tenths` | 80%（2023-10-01〜2026-09-30） | 平成 28 年改正法附則 51 条の 2 |
| `consumption-tax.special-three-tenths` | 70%（個人事業者、2027〜2028 年。前提：申告書への付記） | 国税庁「3割特例」の案内（令和 8 年度改正） |
| `scanner.preservation.important` / `.general` | 重要書類／一般書類のスキャナ保存要件（前提つき） | 電子帳簿保存法施行規則第2条第6項・第7項（e-Gov、2026-12-19 確認） |
| `scanner.minimum-resolution` / `.minimum-gradation` | 200dpi 以上／256階調以上 | 同第2条第6項第2号イ |
| `consumption-tax.input-credit.qualified` | 適格請求書等保存方式の控除（前提：適格請求書等の保存・帳簿記載） | 消費税法第30条第7項（国税庁 Q&A 問113、2026-12-19 確認） |
| `consumption-tax.input-credit.transitional` | 経過措置 80・70・50・30%（取引日で版を選ぶ） | 平成28年改正法附則第52条・第53条（同上） |
| `consumption-tax.input-credit.transitional-cap` | 相手別上限 10億円→1億円（課税期間の開始日で版を選ぶ） | 同上 |
| `specified-record.heavy-penalty-exclusion` | 特定電磁的記録による重加算税の加重措置の適用除外（2027-01-01 施行） | 電子帳簿保存法第8条第5項・施行規則第5条第5項（国税庁一問一答 問65・問79、2026-12-19 確認） |
| `excellent-books.understatement-reduction` | 優良な電子帳簿による過少申告加算税の5%軽減 | 同法第8条第4項 |
| `blue-return.special-deduction.*` | 青色申告特別控除の区分（令和8年分まで 65・55・10万円、令和9年分から 75・65・10万円） | 租税特別措置法第25条の2（国税庁 No.2072・届出案内、2026-12-19 確認） |

- 2026 年の改正で同梱のデータに関わるもの：個人事業者の 3 割特例の創設（上表）。令和 7 年度改正の特定電磁的記録は保存措置（`SpecifiedRecordSystem`、6.20.3）として記録でき、その税務上の効果（重加算税の加重措置の適用除外。過少申告加算税の軽減は優良な電子帳簿、青色申告特別控除は年度で区分が変わる）は Phase 14 で規則として登録した（6.16.6）。法人の関連者間取引の特定事項記載書類（2026-04-01 以後に開始する事業年度、7 年）は、書類の区分を足すときに規則として登録する。

- 採用は帳簿全体の集約（`LegalRuleState`：採用した組と、`(RuleId, RuleVersion)` から規則を引く索引）への `AdoptRuleSet` で行う。同じ組の版の二度目の採用（`RuleSetAlreadyAdopted`）と、採用済みの規則の版を別の内容で含む組（`RuleVersionChanged`。改正は新しい版にする）を拒否する。採用済みの組は変わらない。ユースケースは `Application.Command.LegalRule.AdoptRuleSet`。
- 規則の値は一次資料で確認したものだけを `PrimarySourceChecked` で登録する。解説記事だけを根拠にしない（FR-RUL-002）。
- OWL は専門家のいない利用者が自分で申告の準備まで進めることを前提とする。専門家の確認を記録する状態や、専門家の確認を条件とする操作を作らない（FR-RUL-003）。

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

すべての判定結果（`ComplianceAssessment`・`RetentionResult`・`MethodEligibility`・`TaxAssessment`）は、使用した `LegalRuleRef` を持つ。表示層は帳簿が採用した規則（`findAdoptedRule`）から根拠を必ず添える（FR-RUL-006）。

| 欄 | 表示 |
| --- | --- |
| 規則 | 規則 ID と版（例：「retention.individual.etx 第 1 版」） |
| 出典 | 発行機関・資料名・該当条項 |
| 確認 | `PrimarySourceChecked`：「一次資料で確認（確認日）」／`Draft`：「規則が下書き（要確認）」（判定は `NeedsReview`） |

適合（`Compliant`）の判定でも根拠を省略しない。判定を専門家の保証や税務当局の認定のように表現しない。

判定を表示する画面は、`Interface.Presenter.LegalRule.Review` の `presentRuleBasis`（規則・出典・確認の行）を通して規則を示し、根拠を省略できないようにする。文言は `Interface.Catalog.LegalRule.Review`。

## 6.19.4. 規則の改正と再評価

- 改正は新しい版の追加であり、既存の版を変更しない（FR-RUL-004）。
- 規則を追加しても過去の判定は変わらない。再評価は利用者の操作（`owl compliance reassess`）で新しい判定として記録し、元の判定との関係を残す。

## 6.19.5. テスト観点

- 施行日の前日・当日、経過措置の各段階の開始日・終了日で、選ばれる版が切り替わる。
- 新しい版を追加しても、過去の判定の再現結果が変わらない。
- 下書き・規則なし・版の重複で `NeedsReview` になる。
- 適合の表示にも、規則の版・出典・一次資料の確認日が付く。
- 専門家の確認を記録する状態・それを条件とする操作が存在しない。

## 6.19.6. 専門家に見せる資料（P1）

OWL は、専門家のいない利用者が自分で記帳し、申告の準備まで進められることを前提とする。専門家に相談したいときのために、申告に関わる書類に対応する資料を任意で出力する（FR-RUL-007、`owl export advisor <書類> <期間>`）。

| 納税者 | 書類 |
| --- | --- |
| 個人事業者 | 所得税の青色申告決算書（または収支内訳書）、消費税及び地方消費税の確定申告書と付表 |
| 法人 | 決算書（貸借対照表・損益計算書・株主資本等変動計算書）、勘定科目内訳明細書、法人事業概況説明書、消費税及び地方消費税の確定申告書と付表 |

- 資料は読み取りモデル（`Query.*`）から作る。各数字に、構成要素・用いた規則の版と出典（6.19.3）・方針・会計判断を添え、要確認（`NeedsReview`）のまま残っている項目を先頭に並べる。どの書類を対象にするかは、課税期間の属性（6.18：申告の種類・消費税の計算方式）から決める。Phase 15 で実装した（`owl export advisor [blue-return|income-expense|consumption-tax|corporate-statements|account-breakdown|business-overview]`、CSV・JSON・テキスト）。数字は確定仕訳と記録された税務判定からだけ導出し、判定のない消費税の数字は作らない。書類名・付表名は国税庁の様式一覧で確認した（2026-12-19、出典を資料に含める）が、欄単位の対応付けは未確定として各数字に明記し、推測で欄に当てはめない。
- 出力は記録を変えない。出力したこと・専門家が確認したことを、どの操作の条件にもしない。専門家が確認したかどうかを入力させる欄を作らない。
- 書類の様式そのもの（申告書の作成）は作らない。資料は、利用者または専門家が書類を作るときの根拠の一覧である。
