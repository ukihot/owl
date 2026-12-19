# 6.24. Management（管理会計）

要件定義書 8.24（FR-MGT-001〜014）、DEC-034、DEC-035 を具体化する。

管理会計は財務会計の正本を変えない。分類（分析軸・部門）は仕訳明細の属性と、金額を変えない再分類のイベントで表す。計画・予測・試算（予算・資金繰り予測・仮想帳簿）は正本の Tx にしない。管理会計の操作から生じる仕訳（定期取引・逆仕訳・費用配賦）は、仕訳の下書き（`Draft`）として作り、`post`（6.8.1）を通して利用者が確定する。この節のどの判断も、`JournalPosted` を自動では生成しない。

| 区分 | 表現 | 正本 | 優先度 |
| --- | --- | --- | --- |
| 分析軸・部門・部門階層 | Master の集約（6.24.1・6.24.2）と、明細の属性・再分類のイベント | 記録する | P1 |
| 定期取引・逆仕訳の予定 | 集約（6.24.3・6.24.4）。仕訳は下書きとして生成 | 記録する | P1 |
| 予算・配賦の規則 | 集約（6.24.5・6.24.6） | 記録する（金額は元帳に入らない） | P2 |
| 資金繰り予測 | Query の純粋な計算（6.24.7） | 記録しない | P1（高度なモデルは P2） |
| 仮想帳簿 | 端末ローカルの派生データ（6.24.8） | 記録しない・同期しない | P1 |

## 6.24.1. 分析軸（Dimension）

```haskell
data Dimension = Dimension                       -- 利用者が定める分析軸（製品・案件・地域など）
  { dimensionId :: Id 'KDimension
  , name :: Text
  , values :: Map (Id 'KDimensionValue) DimensionValue   -- 子エンティティ。Dimension のメソッドでだけ作成・変更する
  , status :: Active | Inactive Reason }

data DimensionValue = DimensionValue
  { valueId :: Id 'KDimensionValue, code :: Text, name :: Text
  , validFrom :: Day, validTo :: Maybe Day }

data Axis = OfficeAxis | DepartmentAxis | CustomAxis (Id 'KDimension)   -- 拠点・部門は標準の軸
data AxisRequirement = Required | Optional | NotUsed                    -- 勘定科目ごと（Account が保持する）

-- 仕訳明細（6.8.1）の分類。拠点・部門は型を分けて持ち、利用者の軸は Map で持つ
data LineTags = LineTags
  { office :: Maybe (Id 'KOffice)
  , department :: Maybe (Id 'KDepartment)
  , custom :: Map (Id 'KDimension) (Id 'KDimensionValue) }
```

- `JournalLine` に `tags :: LineTags` を持たせる。拠点は仕訳単位ではなく明細単位で持つ（同じ仕訳の明細ごとに別の拠点・部門に割り当てられる）。
- 勘定科目ごとの割当の要否（`AxisRequirement`）は Account が持つ（`Account.axisRequirements :: Map Axis AxisRequirement`）。既定は `Optional`。
- 確定後の割当の変更は `LineTagsReassigned { entry, line, before, after, reason }` で記録する。`JournalPosted` は変えない（J6）。金額・勘定科目は変わらない。取消・訂正（6.8）は、その時点の割当を引き継ぐ。
- 集計は Query（`DimensionView`）で導出する。明細の割当はイベント列を時点まで再生して求めるので、記録軸（6.14.3）の過去の集計は当時の割当になる。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| MG1 | 軸ごとの集計の合計（未割当 `Unassigned` を含む）は、同じ期間・時点の勘定科目の残高に等しい。 | FR-MGT-001, DEC-034 |
| MG2 | `Required` の軸が欠けた明細を含む仕訳は転記できない（`post` で検証）。 | FR-MGT-001 |
| MG3 | 明細に割り当てる値は、会計日に有効（`validFrom ≤ 会計日 ≤ validTo`）で、使用を停止していない。過去の割当は、停止後も解決できる。 | FR-MGT-001, MS4 |
| MG4 | `LineTagsReassigned` は対象の明細の金額・勘定科目・会計日を変えず、変更前の割当と理由を持つ。 | FR-MGT-001 |
| MG5 | 分析軸の割当は、財務報告（6.12）・税務（6.16）・法定保存（6.20）の計算に入らない。 | FR-MGT-001, DEC-034 |

## 6.24.2. 部門（Department）と部門階層

拠点（Office、6.23.1）は所在地を持つ場所、部門は組織上の所属で、所在地を持たない。両者は別の集約で、明細に独立して割り当てる（`LineTags.office` と `LineTags.department`）。

```haskell
data Department = Department
  { departmentId :: Id 'KDepartment, code :: Text, name :: Text
  , openedOn :: Day, closedOn :: Maybe Day }

data DepartmentHierarchy = DepartmentHierarchy    -- 集約。適用開始日ごとの版を持つ
  { versions :: Map Day HierarchyVersion }        -- キー：適用開始日

newtype HierarchyVersion = HierarchyVersion (Map (Id 'KDepartment) (Maybe (Id 'KDepartment)))  -- 部門 → 親
```

- 階層の変更は `HierarchyVersionAdopted { effectiveFrom, parents, reason }` で新しい版として記録し、過去の版を変えない。
- 期間 `[d0, d1]` の集計は、その期間に有効だった版を使う（期間が版の境をまたぐ場合は、明細の会計日の版で上位の部門に寄せる）。現在の版で組み替えた集計は `Restated HierarchyVersion` を報告の根拠に付けて区別する。
- 上位の部門の金額は配下の末端の部門の合計で導出し、保存しない。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| MG6 | 各版の親子関係は森（循環がない）。 | FR-MGT-002 |
| MG7 | 明細に割り当てる部門は、会計日に有効な版で末端（子を持たない）であり、開設中である。 | FR-MGT-002 |
| MG8 | 上位の部門の集計は配下の合計に等しく、全部門と未割当の合計は MG1 を満たす。 | FR-MGT-002 |

## 6.24.3. 定期取引（RecurringTransaction）

```haskell
data RecurringTransaction = RecurringTransaction
  { recurringId :: Id 'KRecurring
  , template :: Either (Id 'KJournalTemplate) (NonEmpty TemplateLine)   -- 6.23.4
  , schedule :: Schedule
  , amounts :: Map Day (Map Int Positive)          -- 適用開始日 → 明細番号ごとの金額（履歴）
  , startsOn :: Day, endsOn :: Maybe Day
  , status :: Active | Inactive Reason }

data Schedule = Monthly DayOfMonth | Yearly MonthOfYear DayOfMonth
data DayOfMonth = Day Int | EndOfMonth             -- 存在しない日（2/30 など）はその月の末日

newtype Occurrence = Occurrence (Id 'KRecurring, Day)   -- 発生回の識別子
```

- `occurrences :: RecurringTransaction -> DateRange -> [Occurrence]` は純粋関数。発生日は会計日として使う。
- `DraftRecurrence { occurrence }` は、発生回の内容を下書きの仕訳として生成する（`Origin = FromRecurrence Occurrence`、6.8.1 に追加）。転記キー（6.8.3）を `recurrence/<RecurringId>/<発生日>` とし、J7 で二重の確定を防ぐ。
- 未処理の発生回（発生日 ≤ 今日で、確定した仕訳がない）は `RecurringView` で導出する。証憑のない下書きは `EvidenceMissing` を示す（CHK-EVD-01 と同じ判定）。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| MG9 | 一つの発生回から確定する仕訳は高々一つ（転記キー）。 | FR-MGT-003 |
| MG10 | 定期取引の変更・停止は、それを元に確定した仕訳を変えない。 | FR-MGT-003 |

## 6.24.4. 逆仕訳の予定（ReversalSchedule）

見越・繰延の取崩しは、誤りを正す取消（`ReversalOf`、6.8）とは別の由来で表す。

```haskell
-- JournalEntry（6.8.1）に追加
  , reversal :: Maybe ReversalPlan

data ReversalPlan = ReversalPlan { reverseOn :: Day }   -- 既定は翌会計年度（または翌期間）の期首日

-- Origin（6.8.1）に追加
  | ScheduledReversalOf (Id 'KJournal)                   -- 期首の取崩し（取消ではない）
```

- 予定の状態は `Planned | Drafted | Posted | Withdrawn Reason` で、`ReversalView` がイベントから導出する。
- `reverseOn` が到来し、その期間が Open（J5）のとき、`DraftScheduledReversal { entry }` が元の仕訳の貸借を反転した下書きを作る。明細の `LineTags` は引き継ぐ。転記キーは `reversal/<JournalId>`。
- 元の仕訳を取消・訂正する判断（`decideCorrection`、6.17）は、同じ判断で予定を取りやめる（`ReversalWithdrawn`）。訂正後の仕訳に予定を付けるかは、訂正の入力で利用者が指定する。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| MG11 | 一つの仕訳に対する期首の取崩しは高々一つ（転記キー）。締めを繰り返しても重複しない。 | FR-MGT-004 |
| MG12 | 取崩しは元の仕訳の全明細の貸借を反転したもので、会計日は `reverseOn`。 | FR-MGT-004 |
| MG13 | 取消・訂正された仕訳の予定は `Withdrawn` になり、取崩しの下書きを作らない。 | FR-MGT-004 |

## 6.24.5. 予算（Budget、P2）

```haskell
data Budget = Budget
  { budgetId :: Id 'KBudget, fiscalYear :: Id 'KFiscalYear
  , editions :: NonEmpty BudgetEdition }           -- 当初・修正の版。追記だけ

data BudgetEdition = BudgetEdition
  { label :: Text, reason :: Reason
  , cells :: Map (Id 'KAccount, PeriodKey, LineTagsKey) Money }   -- 勘定科目 × 期間 × 分析軸（任意）
```

- 予算の金額は `Money`（正・零・負を許す）。元帳・試算表・`StatementView` に入らない（MG5 と同じ）。
- `BudgetVarianceView` は、実績（指定した時点の確定仕訳）と予算の差額と比率を返す。比率は `Rational` で計算し、表示のときに一度だけ丸める。未確定の仕訳を含める場合は、その旨を根拠に含める（J12）。

## 6.24.6. 費用配賦（Allocation、P2）

```haskell
data AllocationRule = AllocationRule
  { ruleId :: Id 'KAllocation
  , versions :: Map Day AllocationVersion }        -- 適用開始日ごとの版

data AllocationVersion = AllocationVersion
  { source :: (Id 'KAccount, LineTags)            -- 配賦元
  , targets :: NonEmpty LineTags                   -- 配賦先（拠点・部門・分析軸）
  , basis :: BasisKind                             -- 面積・人数・売上高・作業時間など
  , presentation :: SameLine | Reclassify (Id 'KAccount) }   -- 管理上の付替えか、表示区分を変える振替か

data BasisValue = BasisValue { target :: LineTags, value :: Rational, source :: Text, measuredOn :: Day }
```

配賦額の計算（`calculateAllocation`）：

```
配賦元の金額 A（最小通貨単位の整数）、基準の値 w_k（k = 1..n、w_k ≥ 0、Σw_k > 0）
丸める前：  a_k = A · w_k / Σ_j w_j          （Rational）
切り捨て：  f_k = ⌊a_k⌋
端数：      r = A − Σ f_k                     （0 ≤ r < n）
端数の配分：小数部 a_k − f_k の大きい順に r 件へ 1 を足す（同順位は配賦先の識別子の順）
結果：      Σ_k 配賦額_k = A
```

- 結果（`AllocationResult`）に、規則の版・基準の値と出典・`a_k`（丸める前）・端数の配分先を記録する（CLAUDE.md §7：丸めは一度だけ、丸め前の値・結果・方式を記録）。
- 配賦の仕訳は下書きとして作る（`Origin = FromAllocation (Id 'KAllocation) PeriodKey`、転記キー `allocation/<ruleId>/<期間>`）。やり直しは前の配賦の仕訳を取り消してから行う。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| MG14 | 配賦額の合計は配賦元の金額に等しい。配賦額は非負。 | FR-MGT-006 |
| MG15 | 同じ規則・同じ期間の配賦の確定は高々一つ（転記キー）。 | FR-MGT-006 |

## 6.24.7. 確率的資金繰り予測（CashFlowForecast）

予測は `Query.Forecast.*` の純粋関数で計算する。入力は基準の Tx（`--at`）まで再生した状態と `ForecastSpec`、出力は `CashFlowForecastView`。帳簿に記録しない（DEC-035）。

```haskell
data ForecastSpec = ForecastSpec
  { baseAt :: TxRef                  -- 基準の Tx（6.14.1）。記録軸で切り取る
  , origin :: Day                    -- 起点の日
  , horizon :: Int, step :: DayStep | WeekStep
  , floor :: Money                   -- 最低維持残高 L
  , runs :: Int                      -- シミュレーションの回数 R（既定 10,000）
  , seed :: Word64                   -- 乱数のシード
  , model :: ModelVersion            -- 例：settlement-dts/1
  , levels :: [Rational] }           -- 予測区間の水準（0.5・0.8・0.95）

data CashFlowForecastView = CashFlowForecastView
  { spec :: ForecastSpec, opening :: Money, reconciled :: Maybe Day   -- 起点の帳簿残高と照合済みの日
  , bands :: [(Day, Quantiles)]                                       -- 中央値と各区間
  , baseline :: [(Day, Money)]                                        -- 期日ベースの推計
  , liquidity :: LiquidityRisk
  , contributions :: [Contribution]                                   -- 入出金の分布の由来（債権債務・定期取引・予定・モデル）
  , fitted :: [FittedModel]                                           -- パラメータ・学習件数・学習期間
  , warnings :: [ForecastWarning] }                                   -- 学習データの不足など
```

### 6.24.7.1. 入出金の構成（二重計上の防止）

```
B_t = B_0 + Σ_{s=1..t} (I_s − O_s)
I_s, O_s = 未決済の債権債務の決済（6.24.7.2〜3） + 定期取引の発生回（6.24.3） + 予定の入出金 + 将来の取引（6.24.7.5、P2）
```

- `B_0` は起点の日の現金・預金の科目の帳簿残高。照合（6.10）の最終の確認日を `reconciled` に示す。
- 未決済の債権債務は `OpenItemView`（6.9.5）の残額を対象にする。既に債権債務になった取引は 6.24.7.5 の対象から除く（FR-MGT-007）。定期取引の発生回のうち、既に下書き・確定の仕訳があるものは債権債務の側で数え、発生回の側から除く。

### 6.24.7.2. 決済時期の推定（離散時間生存モデル、P1）

決済までの日数を離散時間の生存時間として扱う。式は Saini, Manai, van den Boom, De Iorio, Qian（2024）と、その手法に従う Bilyk（2025）の定式化、および Tutz・Schmid（2016）に従う。

```
T ∈ {1, …, k}：債権 j（取引先 i）の発行（または計上）から決済までの期間（日・週）
ハザード：        λ(t | x) = P(T = t | T ≥ t, x)
応答関数（grouped proportional hazards、補対数対数）：
                  λ(t | x_ij, b_i) = 1 − exp(−exp(η_ijt))
線形予測子：      η_ijt = b_i + γ_0 + Σ_{m=1..3} γ_m B_m(t) + βᵀ x_ij
                  B_m：3 次 B スプラインの基底（時間で変わる基準ハザード）
                  b_i ~ N(0, σ²)：取引先の変量効果（P2。P1 では b_i = 0 の固定効果モデル）
生存関数：        S(t) = Π_{s=1..t} (1 − λ(s))
決済の確率：      P(T = t) = λ(t) · S(t − 1)
期待値：          E(T) = Σ_t t · P(T = t)
尤度（決済済み）：L_ij = λ(T_ij) · Π_{s=1..T_ij−1} (1 − λ(s))
尤度（未決済・打切り C_ij）：L_ij = Π_{s=1..C_ij} (1 − λ(s))
既に a 期間未決済の債権の、今後 h 期間以内の決済：
                  P(T ≤ a + h | T > a) = 1 − S(a + h) / S(a)
```

- 学習データは、決済済みと未決済（右側打切り）の債権債務を期間ごとの二値の観測（person-period 形式）に展開して作る。決済した期間だけを 1 とする。これは補対数対数リンクの二項 GLM の尤度と一致するので、P1 は反復重み付き最小二乗法（IRLS）で推定する。P2 の取引先の変量効果は GLMM（Laplace 近似）または階層ベイズで推定する。
- 説明変数 `x_ij`：金額の対数、支払条件、計上の四半期・暦の効果、取引先の区分、起点で期日を過ぎていた残額の対数、部分決済の履歴（FR-MGT-009）。いずれも学習の時点で記録済みの値だけを使う（6.24.7.6）。
- 比較の基準として、Kaplan–Meier 推定を併せて示す。

```
Ŝ_KM(t) = Π_{t_i ≤ t} (1 − d_i / n_i)
d_i：時点 t_i で決済した件数、n_i：t_i の直前まで未決済で観測されていた件数（打切りを含む）
```

- 取引先ごとの学習件数が少ないとき（既定：決済 20 件未満）は、取引先の区分ごとの推定を使い、`ForecastWarning (SparseCounterparty i n)` を出す。どの区分の件数も足りないときは、確率的な予測を出さず、期日ベースの推計だけを返す（FR-MGT-007）。

### 6.24.7.3. 決済状態の遷移（多状態モデル・競合リスク、P2）

状態を `Open（経過期間の帯ごと） | Settled | WrittenOff` とし、消込（6.9）の記録から期間ごとの遷移を数える。部分決済は `Open` のまま残額が減る遷移として、金額の比率の分布を別に推定する。

```
競合リスクの離散時間モデル（原因 r ∈ {決済, 貸倒れ}）：
  λ_r(t | x) = P(T = t, R = r | T ≥ t, x)
  λ(t | x) = Σ_r λ_r(t | x)
  S(t) = Π_{s=1..t} (1 − λ(s))
  P(T = t, R = r) = λ_r(t) · S(t − 1)
経過期間の帯を状態とする吸収マルコフ連鎖（遷移行列 P = [[Q, R],[0, I]]）：
  N = (I − Q)⁻¹          基本行列：各帯に滞在する期待期間
  B = N R                各帯から決済・貸倒れの各吸収状態に至る確率
```

吸収マルコフ連鎖による売掛金の経過期間の分析は Cyert・Davidson・Thompson（1962）に始まり、Tangsucheeva・Prabhu（2014）は経過期間のマルコフ連鎖と請求書単位のベイズモデルを組み合わせている。`B` の貸倒れの確率は管理会計上の予測であり、貸倒引当金（会計上の見積り）に自動では使わない（FR-MGT-010）。

### 6.24.7.4. モンテカルロ法による統合と流動性リスク（P1）

```
r = 1..R の各経路で：
  各債権債務 j：T_j^(r) を P(T = t | T > a_j)（6.24.7.2）から引き、t = T_j^(r) の期間に残額を入出金する
  定期取引・予定の入出金を加える（P2：6.24.7.3 の部分決済・貸倒れ、6.24.7.5 の将来の取引）
  B_t^(r) = B_0 + Σ_{s ≤ t} (I_s^(r) − O_s^(r))
分位点：     各 t で {B_t^(r)} の経験分位点（中央値と各予測区間）
初到達時間： τ^(r) = min{ t ≥ 0 : B_t^(r) ≤ L }（なければ ∞）
資金不足の確率：p̂ = (1/R) Σ_r 1[τ^(r) ≤ H]
最低残高：   m^(r) = min_{t ≤ H} B_t^(r)
CFaR_α：     q_α(B_H) − median(B_H)     （B_H の下側 α 分位点と中央値の差）
期待ショートフォール：ES_α = E[ L − m | m ≤ q_α(m) ] の経験平均
必要な流動性：c_α = max(0, L − q_α(m))     （追加資金 c で P(m + c ≤ L) ≤ α となる最小の c）
```

- 推定値のモンテカルロ誤差を併せて示す（FR-MGT-012）。資金不足の確率の標準誤差は `√(p̂(1 − p̂)/R)`、区間は Wilson の区間とする。合計の予測の誤差の分散は、Baynes ほか（2022、arXiv:2201.03367）の式（6）`Var(X − μ̂) = σ²(1 + 1/R)` に従い、過程のばらつき `σ²` とモンテカルロの誤差 `σ²/R` を分けて示す。
- 金額は最小通貨単位の `Integer` で足し合わせる（`Money`）。確率と分位点の水準は `Double` で扱い、表示のときに丸める。

### 6.24.7.5. 将来の取引（P2）

まだ債権債務になっていない売上・仕入・経費の件数と金額を、構造時系列モデルで予測する。

```
y_t = μ_t + γ_t + βᵀ x_t + ε_t,       ε_t ~ N(0, σ_ε²)
μ_{t+1} = μ_t + δ_t + η_t,            η_t ~ N(0, σ_η²)        （局所線形トレンド）
δ_{t+1} = δ_t + ζ_t,                  ζ_t ~ N(0, σ_ζ²)
γ_{t+1} = − Σ_{s=1..S−1} γ_{t+1−s} + ω_t,  ω_t ~ N(0, σ_ω²)     （季節成分、周期 S）
不定期の入出金（複合ポアソン過程）：N_t ~ Poisson(ν)、Y_1, Y_2, … i.i.d.、Z_t = Σ_{k=1..N_t} Y_k
```

- 状態空間モデルとしてカルマンフィルタで推定し、予測の分布から経路ごとに値を引く。予測した取引の入出金の時期は 6.24.7.2 の決済時期の分布で決める。収入と支出の相関は、売上と仕入の系列の誤差の共分散として推定する。
- これらのモデルは、6.24.7.6 の検証で比較の基準より精度が改善した場合にだけ採用する（DEC-035）。

### 6.24.7.6. 予測精度の検証（P1）

過去の起点 `o_1 < o_2 < …`（ローリングオリジン）ごとに、`--at` で起点の時点に記録済みだった Tx だけを再生して（`asRecordedAt`、6.17.9）予測し、その後の実績と比べる。会計日だけで切り取らない（後から記録した事実・決済・訂正の混入を防ぐ）。

```
MAE   = (1/n) Σ |y_t − ŷ_t|
RMSE  = √((1/n) Σ (y_t − ŷ_t)²)
MASE  = MAE / ((1/(n−m)) Σ_{t=m+1..n} |y_t − y_{t−m}|)      （m：季節周期。非季節なら 1）
Brier = (1/n) Σ (p_i − o_i)²                               （p_i：予測した確率、o_i ∈ {0, 1}）
CRPS（標本による推定）= (1/R) Σ_r |X^(r) − y| − (1/(2R²)) Σ_r Σ_s |X^(r) − X^(s)|
Pinball_τ(q, y) = max(τ (y − q), (τ − 1)(y − q))
区間の被覆率 = 実績が予測区間に入った割合（名目の水準と比べる）
較正 = 予測した確率の区間ごとの、実際の発生率
```

モデルの比較は、同じ起点の集合での平均で行い、結果を `ForecastValidationView` に残す。

### 6.24.7.7. 再現性（P1）

- 乱数は `seed` から作る分割可能な疑似乱数（SplitMix64）で生成し、債権債務ごと・経路ごとにシードを分ける（`split` の順は債権債務の識別子の順で固定）。時計・実行環境・並列度に依存させない。
- 合計は固定した順序で足す。同じ `ForecastSpec`・同じ基準の Tx・同じ版の OWL なら、同じ結果になる。
- `CashFlowForecastView.spec` と `fitted` に、基準の Tx・モデルの版・推定したパラメータ・シード・計算条件を含める。結果は正本に記録しない（必要なら再計算する）。

### 6.24.7.8. 出典

| 文献 | 確認した内容 | 確認の方法 |
| --- | --- | --- |
| Saini, S., Manai, G., van den Boom, W., De Iorio, M., Qian, F. (2024). Invoice level forecasting with discrete survival methods for effective forecasting of account receivables in supply chain. *Discover Analytics* 2, 5. doi:10.1007/s44257-024-00013-2 | 請求書単位の離散時間生存分析、補対数対数（grouped proportional hazards）、取引先の変量効果を持つ GLMM、時間で変わる基準ハザード | 書誌は図書館の目録とBilyk（2025）の参考文献で確認。本文は出版社のサイトが取得を拒んだため未確認。式は Bilyk（2025）の再現（式 3.1〜3.7）による |
| Bilyk, O. (2025). Master's thesis, Kyiv School of Economics | 式 3.1〜3.7（ハザード、補対数対数、B スプラインの基準ハザード、変量効果 `b_i ~ N(0, σ²)`、尤度、`P(T = t)`、`E(T)`） | 本文を確認 |
| Tutz, G., Schmid, M. (2016). *Modeling Discrete Time-to-Event Data*. Springer | 離散時間生存モデルの定式化と推定（Bilyk が依拠） | 書誌のみ |
| Baynes, S., Cotter, S., Russell, P., Ryan, E., Waite, T. (2022). Efficient forecasting and uncertainty quantification for large scale account level Monte Carlo models of debt recovery. arXiv:2201.03367 | 口座単位のモンテカルロの集計、予測区間の分散の式（6） | 本文を確認。学術誌への掲載は確認できなかった |
| Tangsucheeva, R., Prabhu, V. (2014). Stochastic financial analytics for cash flow forecasting. *International Journal of Production Economics* 158, 65–76. doi:10.1016/j.ijpe.2014.07.019 | 経過期間のマルコフ連鎖と請求書単位のベイズモデルの組合せ、バックテスト | 書誌と要旨を確認。本文は未確認 |
| Cyert, R. M., Davidson, H. J., Thompson, G. L. (1962). Estimation of the allowance for doubtful accounts by Markov chains. *Management Science* 8(3) | 吸収マルコフ連鎖による売掛金の分析 | 書誌のみ（標準的な式 `N = (I − Q)⁻¹`、`B = NR` を使う） |

## 6.24.8. 仮想帳簿（SandboxBook、P1）

```haskell
data SandboxBook = SandboxBook
  { sandboxId :: Id 'KSandbox, name :: Text
  , base :: TxRef                       -- 起点（6.14.1）
  , txs :: [(TxHeader, [DomainEvent])]  -- 仮想帳簿の中だけの Tx
  , createdAt :: UTCTime }
```

- 状態は「起点の祖先だけの再生」＋「仮想帳簿の Tx の再生」で得る。仮想帳簿の Tx も、正本と同じ `decide`・`post` で検証する（同じユースケースのハンドラを、仮想帳簿の状態に対して呼ぶ）。
- 保存は端末ローカル領域の `.owl/sandbox/<sandbox-id>/` に、正本と同じ形式の保存オブジェクトとして置く（暗号化は 9.8 の後）。`store/` と Manifest に入れず、Gossip・同期・バックアップの対象にしない。
- 仮想帳簿の Tx は `Infrastructure.Store.Tx.appendTx` を通らない。`OpenBook` は正本と仮想帳簿を型で区別し（`Canonical | Sandbox SandboxId`）、締め・報告版の承認と交付・Membership・同期のユースケースは `Canonical` でだけ受け付ける。
- 仮想帳簿から出す財務情報・差分には、`Sandbox`・起点・正本との差分（6.14.4 の意味的差分）を必ず付ける。起点の後に正本が進んでいれば `Stale (末端の Tx)` を示す。
- 正本への反映は、仮想帳簿の Tx を取り込まず、利用者が正本に対して同じ操作をやり直す（現在の状態で検証し直す）。破棄は `.owl/sandbox/<id>/` を消すだけで、正本は変わらない。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| MG16 | 仮想帳簿の操作は、正本の `store/`・Manifest・同期の状態を変えない。 | FR-MGT-008, DEC-034 |
| MG17 | 仮想帳簿の報告は承認・交付できず、すべての出力に仮想帳簿であることと起点を示す。 | FR-MGT-008 |

## 6.24.9. コマンドとイベント

| コマンド | イベント | 内容 |
| --- | --- | --- |
| `RegisterDimension` / `AddDimensionValue` / `ChangeDimensionValue` / `DeactivateDimension` | `DimensionRegistered` / `DimensionValueAdded` / `DimensionValueChanged` / `DimensionDeactivated` | 分析軸と値（MG3） |
| `SetAxisRequirement { account, axis, requirement }` | `AxisRequirementSet` | 勘定科目ごとの要否（MG2） |
| `ReassignLineTags { entry, line, tags, reason }` | `LineTagsReassigned` | 確定後の割当の変更（MG4） |
| `RegisterDepartment` / `CloseDepartment` | `DepartmentRegistered` / `DepartmentClosed` | 部門 |
| `AdoptHierarchyVersion { effectiveFrom, parents, reason }` | `HierarchyVersionAdopted` | 部門階層の版（MG6） |
| `RegisterRecurring` / `ChangeRecurringAmount` / `StopRecurring` | `RecurringRegistered` / `RecurringAmountChanged` / `RecurringStopped` | 定期取引 |
| `DraftRecurrence { occurrence }` | `JournalDrafted`（`FromRecurrence`） | 発生回の下書き（MG9） |
| `Post`（`reversal` 付き） | `JournalPosted` | 逆仕訳の予定を持つ仕訳 |
| `DraftScheduledReversal { entry }` | `JournalDrafted`（`ScheduledReversalOf`） | 取崩しの下書き（MG11・MG12） |
| （`decideCorrection` の一部） | `ReversalWithdrawn` | 予定の取りやめ（MG13） |
| `RecordBudgetEdition`（P2） | `BudgetEditionRecorded` | 予算の版 |
| `AdoptAllocationVersion` / `DraftAllocation`（P2） | `AllocationVersionAdopted` / `JournalDrafted`（`FromAllocation`） | 配賦（MG14・MG15） |

## 6.24.10. 照会

| 読み取りモデル | 答える問い | 要件 |
| --- | --- | --- |
| `DimensionView` | 軸・部門・拠点ごと（組合せを含む）の残高と未割当、元帳との一致、割当の変更履歴 | FR-MGT-001, FR-MGT-002 |
| `RecurringView` | 定期取引の今後の発生回と未処理の発生回、元の定期取引から確定した仕訳 | FR-MGT-003 |
| `ReversalView` | 逆仕訳の予定の状態（予定・下書き・確定・取りやめ）と未処理 | FR-MGT-004 |
| `BudgetVarianceView`（P2） | 予算と実績の差異（版・期間・科目・分析軸） | FR-MGT-005 |
| `AllocationView`（P2） | 配賦額と、規則の版・基準の値と出典・丸める前の値・端数の配分 | FR-MGT-006 |
| `CashFlowForecastView` | 資金残高の分布・資金不足の確率と時期・必要な流動性と、その由来・前提・モデル | FR-MGT-007, 009〜012, 014 |
| `SettlementTimeView` | 取引先ごとの決済までの日数の分布・期日までの決済の確率・学習件数 | FR-MGT-009 |
| `ForecastValidationView` | 起点ごとの予測と実績、評価指標、モデルの比較 | FR-MGT-013 |
| `SandboxView` | 仮想帳簿の起点・正本との差分・古くなったか | FR-MGT-008 |

## 6.24.11. テスト観点

- MG1・MG8：分析軸・部門・拠点の集計の合計が科目の残高と一致し、未割当を含めて漏れがないこと（性質テスト。割当のある明細とない明細を混ぜ、`cover` で両方の割合を保証する）。
- MG2・MG3・MG7：必須の軸の欠落、期間外の値、末端でない部門を拒否し、正しい割当を拒否しないこと。
- MG4：再分類の前後で試算表が変わらず、過去の時点の集計は当時の割当になること。
- MG9・MG11・MG15：同じ発生回・同じ仕訳の取崩し・同じ期間の配賦を二重に確定できないこと。締めを繰り返しても取崩しが増えないこと。
- MG13：元の仕訳を取消・訂正すると、取崩しの予定が取りやめになること。
- MG14：配賦額の合計が配賦元に一致すること（巨大な金額・基準が 0 の配賦先・同じ小数部の境界値を含む）。
- 予測：同じ `ForecastSpec` から同じ結果になること（再現性）。打切りを除いて推定した生存関数と比べ、打切りを含めた推定が偏らないこと。期日を過ぎた債権が期日に回収されたものとして扱われないこと。学習件数が少ないときに警告が出て、区間を狭めないこと。記録軸で切った過去の起点の予測に、起点より後に記録した Tx が入らないこと（データリークのテスト）。
- 離散時間生存モデルの推定は、既知のパラメータから生成した疑似データでパラメータを回復できることを確かめる（補対数対数・打切りあり）。Kaplan–Meier 推定は、教科書の数値例と一致することを確かめる。
- MG16・MG17：仮想帳簿の操作の前後で、正本のファイル・Manifest・同期の告知が変わらないこと。仮想帳簿の報告を承認・交付できないこと。

## 6.24.12. 実装メモ（Phase 16）

- 基準ハザードの基底は、3 次 B スプラインの代わりに `log t` の自然スプライン（結節点 1・2・3・4、3 自由度）で近似している。person-period 行は（期間・共変量・結果）で集約し、重み付き IRLS で推定する。
- 取引先ごとの学習件数が少ない場合は警告を出し、全体の推定を使う。取引先区分ごとの推定は未実装。
- 仮想帳簿の端末ローカル保存（`.owl/sandbox/`）と、未消込明細・定期取引から予測入力を組み立てる入口、CLI/TUI 入口は未実装（課題管理表 T16-01〜T16-06）。

## 6.24.13. 実装メモ（Phase 17）

- 予算（6.24.5）は `Budget` 集約として管理会計の状態に持ち、版は追記だけする。`BudgetVarianceView` は確定仕訳（任意で下書き）の実績を科目×年月×割当で集計し、予算にないセルの実績も予算0の行として出す。比率は有理数で持ち表示時に一度だけ丸める。
- 費用配賦（6.24.6）は `calculateAllocation` が有理数で丸める前の値を記録し、端数は小数部の大きい順（同順位は配賦先の順）に配る（MG14）。`draftAllocation` は配賦元の確定実績から下書きを作り、転記キーで二重を防ぐ（MG15）。確定は利用者の操作による。
- 多状態モデル（6.24.7.3）は `Query.AdvancedForecast`：原因別ハザードから Aalen–Johansen 型の累積発生関数、経過期間の帯の吸収マルコフ連鎖（基本行列・吸収確率・期待滞在期間、Cyert・Davidson・Thompson 1962）、部分決済比率の分布要約。
- 階層ベイズは取引先の変量効果を持つ補対数対数ハザード（Saini et al. 2024、Bilyk 2025）を Metropolis-within-Gibbs で標本化する。部分プーリングで学習件数の少ない取引先の効果は全体へ縮む。同じシードでは再現する。
- BSTS（6.24.7.5）は Scott & Varian (2014) の局所線形トレンド＋季節成分の状態空間モデルをカルマンフィルタで推定し、分散比の格子で尤度を最大化、予測分布はシミュレーションで得る。スパイク・アンド・スラブによる説明変数選択と、収入・支出の誤差共分散は未実装。
- 不定期の入出金は複合ポアソン過程の頻度・金額平均・分散を推定する。モデルの採用は検証で基準より改善した場合だけ（DEC-035）。
- 画面は管理会計画面（予算・配賦・予測タブ）として、brick の Table（金額列右寄せ）・ProgressBar の比率メーター・スパークライン・予測区間の帯をレトロ部品で描く。TUI 本体への組み込み（Mode・キー）は残り。

### 出典（追加）

| 文献 | 確認した内容 | 確認の方法 |
| --- | --- | --- |
| Scott, S. L., Varian, H. R. (2014). Predicting the present with Bayesian structural time series. *Int. J. Mathematical Modelling and Numerical Optimisation* 5(1/2), 4–23 | 構造時系列＋スパイク・アンド・スラブ回帰＋モデル平均、カルマンフィルタと MCMC | 本文（著者公開版）を確認 |
| Aalen, O. O., Johansen, S. (1978). An empirical transition matrix for non-homogeneous Markov chains based on censored observations. *Scand. J. Statist.* 5, 141–150 | 多状態の遷移確率の行列積推定、競合リスクの累積発生 | Therneau・Crowson・Atkinson (2016) の解説で式を確認 |
