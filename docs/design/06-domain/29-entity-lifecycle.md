# 6.29. EntityLifecycle（法人化・承継・関係当事者・継続企業）

事業者の形態が変わっても帳簿を使い続けるための設計。要件は 8.28（FR-LFC-*、FR-RPY-*、FR-GCN-*）。個人事業者に特化せず、法人化の前後で Organization（6.22）と Actor（6.25）を継続し、Taxpayer（6.18）と Book（6.1）は新しく始めることを原則とする。

## 6.29.1. 原則

- 納税者の形態（個人事業者／法人）は納税者そのものの属性とし、課税期間ごとの属性（`PeriodProfile`）で形態を切り替える経路は作らない。法人化は新しい納税者の登録として扱う。
- 承継は旧帳簿と新帳簿を結ぶイベントであり、どちらの帳簿の過去も書き換えない。開始残高は承継イベントから導出し、明細ごとに旧帳簿の記録への参照を持つ。
- 科目テンプレート（付録A）、税務規則のパック、報告様式は形態に応じて選択する。元入金・事業主貸借に相当する科目は、法人では資本金・役員貸付金等に置き換わるが、科目の識別子と履歴の扱いは既存のマスタの規則（DEC-033）に従う。

## 6.29.2. 型（案）

```haskell
data Succession = Succession
  { successionId :: Id 'KSuccession
  , successionKind :: Incorporation | BusinessTransfer | BusinessSuccession
                    | Merger | CompanySplit
  , successionOn :: Day
  , successionFrom :: (OrganizationId, BookId)  -- 旧帳簿
  , successionTo :: (OrganizationId, BookId)    -- 新帳簿（Organization は通常同一）
  , successionConsideration :: Cash | Shares | LoanReceivable | NoConsideration
  , successionItems :: [SuccessionItem]
  }

data SuccessionItem = SuccessionItem
  { itemSource :: SuccessionSource   -- 旧帳簿の資産・契約・債権債務・取引先への参照
  , itemValuation :: Money           -- 移転時の評価額
  , itemValuationBasis :: Text       -- 評価の根拠
  }

data RelatedParty = RelatedParty
  { relatedPartyId :: Id 'KRelatedParty
  , relatedPartyCounterparty :: CounterpartyId
  , relatedPartyKind :: Owner | Officer | Shareholder | Family | GroupCompany
  , relatedPartyValidFrom :: Day
  , relatedPartyValidTo :: Maybe Day
  }
```

## 6.29.3. 不変条件（案）

| ID | 不変条件 |
| --- | --- |
| LC1 | 承継イベントの旧帳簿と新帳簿は異なる帳簿である。同じ帳簿への承継は作らない |
| LC2 | 開始残高の各明細は承継項目への参照を持つ。参照のない開始残高は、承継によらない期首残高として区別する |
| LC3 | 承継しなかった資産・契約は旧帳簿に残り、新帳簿から参照できない |
| LC4 | 関係当事者の有効期間は重ならない（同じ取引先について）。期間外の取引は関係当事者取引として集計しない |
| LC5 | 決算期変更による短縮事業年度は、既存の会計年度と重ならず、変更の記録なしに作らない |
| LC6 | 廃業・清算の記録後も保存義務の評価は継続し、保存期間内の削除は拒否する（6.20） |

## 6.29.4. 既存集約との関係

- Taxpayer（6.18）：形態を納税者の属性へ移す。消費税の基準期間、インボイス登録等は新しい納税者で改めて評価する。
- Contract（6.26）：承継する契約は新帳簿に引き継ぎ、旧帳簿の契約は承継日で終了として記録する。期限エンジン（6.27）は新帳簿側で導出を続ける。
- Preservation（6.20）：保存義務は納税者ごとに評価し、承継で旧帳簿の義務が消えない。
- Reporting（6.12）：継続企業の評価は報告版に紐付ける。決算期変更時は比較期間の長さの違いを表示する。
- Management（6.24）：私的利用の按分は費用配賦の規則として版を持ち、関係当事者への負担として記録する。

## 6.29.5. テスト観点

- 法人化の筋書き：旧帳簿の資産・契約の一部を選択して承継し、新帳簿の開始残高と系譜が辿れること。選択しなかった項目が新帳簿に現れないこと。
- 関係当事者の期間境界（有効期間の前日・当日・翌日）で集計対象が切り替わること。
- 短縮事業年度の重なり拒否と、比較表示での期間長の明示。
- 廃業記録後も保存期間内の証憑削除が拒否されること。
