# 6.28. ProductionAsset と収益の特殊論点（制作資産・補助金・ロイヤリティ）

長期間の制作を経て収益を得る事業のための設計。要件は 8.27（FR-PDC-*、FR-GRT-*、FR-ROY-*）。減損の測定、棚卸資産評価、複雑な収益認識は既存の未対応範囲（付録B）であり、ここでは判断・見積り・根拠の記録と、既存集約への接続だけを定める。

## 6.28.1. 置き場所

- 制作プロジェクトは新しい集約 `ProductionProject` とし、分析軸（6.24）とは分ける。分析軸は集計の分類であり、資産計上の単位ではないためである。
- 資産計上した制作費は Asset（6.15）の経済的資源として台帳に載せ、プロジェクトと相互参照する。償却は Asset の定額法の仕組みを再利用する。
- 資産計上／費用化、補助金の認識時期、圧縮記帳の適用、変動対価の制約は、いずれも Decision（6.7）の会計判断または税務上の判断として記録する。新しい判断の型を追加する場合は、判断の入力・結果・根拠・方針・主体・時点を持つ既存の形（DEC-021）に従う。

## 6.28.2. 型（案）

```haskell
data ProductionProject = ProductionProject
  { projectId :: Id 'KProductionProject
  , projectTitle :: Text
  , projectState :: Producing | Completed Day | Released Day | Abandoned Day
  , projectAsset :: Maybe (Id 'KAsset)   -- 資産計上した場合の台帳の資源
  }

data CapitalizationDecision
  = CapitalizeProductionCost (Id 'KProductionProject)  -- 資産計上
  | ExpenseProductionCost                              -- 発生時費用
  -- 判断の根拠・方針・主体は Decision 側が持つ

data Grant = Grant
  { grantId :: Id 'KGrant
  , grantCounterparty :: Maybe CounterpartyId
  , grantConditions :: [GrantCondition]  -- 使途・実績報告・返還条件
  , grantState :: Decided | Received | ConditionsMet | RepaymentRequired
  }

data VariableConsiderationEstimate = VariableConsiderationEstimate
  { estimateContract :: Id 'KContract    -- 契約台帳（6.26）のロイヤリティ契約
  , estimateMethod :: ExpectedValue | MostLikelyAmount
  , estimateAmount :: Money
  , estimateConstraint :: Maybe (Money, Text)  -- 制約後の金額と根拠
  , estimateRecordedOn :: Day
  }
```

## 6.28.3. 不変条件（案）

| ID | 不変条件 |
| --- | --- |
| PD1 | プロジェクトの状態遷移は 制作中→完成→公開・販売開始、または制作中→中止 のみ。逆行は訂正として記録する |
| PD2 | 資産計上したプロジェクトの制作費累計は、台帳の資源の取得原価と一致する（配賦分を含む） |
| PD3 | 中止したプロジェクトには回収可能性の評価の記録、または評価しない理由の記録が必須 |
| PD4 | 補助金の繰延残高は、受領額から収益認識額と返還額を引いた額と一致する |
| PD5 | 変動対価の見積りは上書きせず、変更は新しい見積りとして追加する。確定額との差異は照合で追跡できる |

## 6.28.4. 既存集約との関係

- Fact（6.5）：制作費の発生、完成、公開、中止、補助金の交付決定・受領・条件充足、ロイヤリティの報告は経済的事実として記録する。
- Contract（6.26）：ロイヤリティ・ライセンス契約は契約台帳に登録し、報告期間と支払条件から期限（6.27）を導出する。
- Tax（6.16）・LegalRule（6.19）：圧縮記帳等の税務上の判断は規則データで評価し、財務会計上の判断と分ける（DEC-017）。
- Management（6.24）：間接費の配賦は費用配賦の規則を参照する。プロジェクト別集計は元帳と一致させる。

## 6.28.5. テスト観点

- 状態遷移の禁止（完成前の中止、公開後の制作中への逆行）の拒否。
- 制作費累計と資産台帳の一致（直接費のみ／配賦あり）。
- 補助金の繰延残高の導出（受領→一部認識→返還）。
- 見積りの履歴保持と、確定額との差異の導出。
