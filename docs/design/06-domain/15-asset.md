# 6.15. Asset Subledger（経済的資源・固定資産）

DEC-013 により、基本管理・定額法による償却額の自動計算と償却仕訳の生成・処分・見積り変更の履歴を初期リリース（P0）に含める。基準ごとの複数評価（FR-AST-004）、定額法以外の償却方法、減損・再評価、構成部分別償却、税務上の資産評価は P2 とする。

## 6.15.1. 集約

```haskell
data EconomicResource = EconomicResource         -- 現実の資源（FR-AST-001〜003）
  { resourceId :: Id 'KResource, name :: Text
  , acquiredOn :: Day, availableOn :: Maybe Day  -- 取得日と使用可能日の区別（FR-AST-006）
  , serial :: Maybe Text
  , acquisition :: [Id 'KFact], disposal :: Maybe (Id 'KFact) }

data AssetValuation = AssetValuation             -- 会計上の評価（FR-AST-002）
  { resource :: Id 'KResource
  , framework :: FrameworkRef                    -- 初期は帳簿の方針の参照基準のみ
  , recognition :: Id 'KDecision                 -- CapitalizePPE の確定判断（FR-AST-005）
  , accounts :: AssetAccounts                    -- 資産科目、減価償却累計額科目、減価償却費科目
  , estimates :: NonEmpty EstimateVersion        -- 見積りの履歴。先頭が最新（FR-AST-011）
  , disposal :: Maybe Disposal }

data EstimateVersion = EstimateVersion
  { effectiveFrom :: Day, conditions :: DepreciationConditions
  , decision :: Id 'KDecision }                  -- 根拠となる Estimate 判断（理由・前提を持つ）

data DepreciationConditions = DepreciationConditions   -- FR-AST-007
  { cost :: Money, depreciable :: Money, usefulLifeMonths :: Int, residual :: Money
  , method :: StraightLine, startOn :: Day, policy :: PolicyRef }
```

仕訳明細は任意で `resource :: Maybe (Id 'KResource)` を持ち、資産科目・累計額科目への明細と資源を結び付ける（6.8.1）。

## 6.15.2. 計算

```haskell
schedule :: RoundingMode -> AssetValuation -> [ScheduledCharge]   -- 償却予定。保存しない
data ScheduledCharge = ScheduledCharge { period :: PeriodId, amount :: Money, calc :: Calculation }
carryingAmount :: Id 'KResource -> AsOf -> BookState -> CarryingAmount   -- 取得・償却累計・その他の内訳
```

- 定額法：使用可能日の属する月から月割で計上する。各月の額は「（償却対象額 − 計上済み額）/ 残存月数」を方針の端数処理で丸め、最終月で丸め差を吸収する。各月の計算過程を `Calculation` として残す（FR-AST-008, FR-TRC-014）。
- 償却予定（`schedule` の結果）と確定償却（転記済み仕訳）を区別して表示する（FR-AST-009）。
- 帳簿価額の内訳は、資源に結び付いた確定明細から導出する（FR-AST-010）。

## 6.15.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| AS1 | 資産評価は、資源（または取得の経済的事実）を対象とする `CapitalizePPE` の確定判断を必要とする。取得原価はその判断の認識額と一致する。 | FR-AST-005 |
| AS2 | 償却は使用可能日の属する月より前に計上しない。使用可能日が未設定なら償却しない。 | FR-AST-006 |
| AS3 | 一つの資源・一つの期間の償却仕訳（下書きを含む）は高々一つ（転記キー `adj:dep:<資源>:<期間>`）。 | FR-AST-013, INV-008, AC-061 |
| AS4 | 償却累計額は償却対象額を超えない。 | FR-AST-008 |
| AS5 | 見積りの変更は Open な期間の日付から将来に向かって適用する。変更時点の帳簿価額を新しい基礎とし、過去の確定償却は変更しない（IAS 8 を参照）。 | FR-AST-011 |
| AS6 | 処分後は償却しない。処分日はその月までの償却を確定した後でなければならない。 | FR-AST-012 |

## 6.15.4. コマンド

| コマンド | 内容 |
| --- | --- |
| `RegisterResource` | 資源の登録（取得事実を関連付ける） |
| `EstablishValuation` | `CapitalizePPE` の確定判断と償却条件から資産評価を作成。条件は Estimate 判断として同じ Tx で記録 |
| `ReviseEstimate { conditions, effectiveFrom, reason }` | 新しい Estimate 判断（旧判断を Supersede）と見積り版の追加 |
| `RunDepreciation { period, post }` | 対象期間に予定のある全資産について、Measurement 判断（`Calculation` 付き、主体 = System）と償却仕訳（決算整理）を一つの Tx で作成する。仕訳は下書きとして生成し、確定は利用者の確認を経る（影響確認の後の対話確認、または `--post --yes`）。同じ転記キーの下書き・確定仕訳が既にある資産には何も作らない（DEC-013, AC-060, AC-061） |
| `DisposeAsset { fact, date, proceeds }` | 処分の経済的事実を対象とする判断と、取得原価・累計額の消去と売却損益の仕訳案を作成し、利用者の確認後に転記 |

## 6.15.5. 元帳との整合と制約

- 資産評価の帳簿価額の合計と、資産科目・累計額科目の元帳残高を突き合わせる（FR-AST-014, CHK-AST-02）。資源に結び付かない資産科目の明細は「資産台帳の管理対象外の金額」として明示する。
- 減損、再評価、構成部分別償却、定額法以外の償却方法は未対応として報告の `limitations` に表示し、未実施を理由に会計上問題がないとは扱わない（FR-AST-015）。
- 取得から処分までの経緯は、資源を起点とする会計グラフで確認できる（FR-AST-012）。

## 6.15.6. テスト観点

- 2027-01-10 取得・2027-02-01 使用可能・取得原価 1,000,000・耐用 60 か月・残存 0 の場合、2 月から月 16,666 円（切捨て）、最終月で丸め差を吸収し、合計が 1,000,000 になる（AS2, AS4）。
- 償却仕訳は下書きとして生成され、確認なしでは転記されない（AC-060）。
- 同じ期間の `RunDepreciation` の再実行で仕訳が増えない（AS3, AC-061）。
- 見積り変更後、過去の償却仕訳が不変で、以後の予定だけが変わる（AS5）。
- 処分後の償却が行われない（AS6）。
