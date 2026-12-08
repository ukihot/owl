# 6.5. Fact（経済的事実）

## 6.5.1. BusinessEvent 集約

```haskell
data BusinessEvent = BusinessEvent
  { factId :: Id 'KFact
  , revisions :: NonEmpty Revision      -- 先頭が最新。確定後の変更は改訂として追加
  , origin :: Observed (NonEmpty (Id 'KObservation)) | Manual Reason
  , knownOn :: KnownOn                  -- 知った日（6.17.2。省略時は記録日で、省略を区別する）
  , status :: Draft | Confirmed | Retracted Reason }

data Revision = Revision
  { revNo :: Int, content :: FactContent, reason :: Maybe Reason
  , kind :: CorrectsRecord | AddsInformation     -- 情報の変化の種類（6.17.3 ①）
  , knownOn :: KnownOn }

data KnownOn = Declared Day | DefaultedToRecordedDay Day   -- 記録日より後の日は拒否する（FR-HIS-013）

data FactContent = FactContent
  { kind :: FactKind, dates :: FactDates, description :: Text
  , counterparty :: Maybe (Id 'KCounterparty), amount :: Money
  , items :: [Text]                     -- 対象となる物品・サービス
  , contract :: Maybe Text }

data FactKind
  = Sale | Purchase | Receipt | Payment | ResourceAcquisition | ResourceDisposal
  | Borrowing | Repayment | Transfer | CapitalContribution
  | OwnerContribution | OwnerDrawing | Return | Refund | OtherFact Text
```

`FactKind` は FR-EVT-004 の 14 種を網羅する。勘定科目・仕訳を持たない（FR-EVT-002, 3.2）。記録者・記録日時は Tx ヘッダから得る（FR-EVT-001）。

## 6.5.2. 事実間の関係（FactLink）

```haskell
data FactLink = FactLink
  { linkId :: Id 'KLink, from, to :: Id 'KFact
  , kind :: Settles | Returns | Refunds | RelatedTo | Modifies   -- Modifies：契約変更等の新しい事実が元の事実を変更する
  , amount :: Maybe Money, status :: Active | Revoked Reason }
```

例：「代金の支払い」 `Settles` 「機材の取得」（FR-EVT-005）。契約変更は改訂ではなく新しい事実として記録し、`Modifies` で元の事実と関係付ける（自己参照・循環・同じ組の重複を禁止する）。取消（`Retracted`）は「実在しなかった」ことを表し、知った日を持つ。会計上の消込（6.9）とは別物であり、事実の関係を記録する。

## 6.5.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| F1 | 下書きは自由に編集・破棄できる。確定後の変更は理由付きの改訂のみ。 | 3.5, FR-EVT-007 |
| F2 | 改訂は過去の版を消さない。各版はいずれかの Tx で記録された内容として残る。 | FR-EVT-007 |
| F3 | 改訂は確定仕訳を変更しない。改訂前の版に基づく会計判断は「要再判断（Stale）」として導出される。 | FR-EVT-008 |
| F4 | 記録の誤り（実際には起きていない）は `Retracted` とする。返品・返金など現実に起きた取消は新しい事実（`Return`, `Refund`）として記録する。両者を混同しない。 | FR-COR-010 |
| F5 | 取消済みの事実を新しい会計判断の対象にできない。取消済み事実に確定判断・確定仕訳が残る場合は `CHK-DEC-02` で警告する。 | FR-TRC-007 |
| F6 | 手動記録は記録理由を必須とする。 | FR-EVT-003 |

コマンド：`RecordFact`（Draft または Confirmed）、`EditDraftFact`, `DiscardDraftFact`, `ConfirmFact`, `ReviseFact { content, reason }`, `RetractFact { reason }`, `LinkFacts`, `RevokeFactLink { reason }`。

会計処理を伴わない事実（FR-EVT-009）：仕訳を作らないことを `NonRecognition` の会計判断として記録する（6.7）。「判断がまだない」と「仕訳を作らないと判断した」を区別できる。
