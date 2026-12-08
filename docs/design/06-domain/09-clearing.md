# 6.9. Clearing（債権債務・消込）

## 6.9.1. 未消込明細（OpenItem：導出）

未消込明細は保存しない。`openItem = True` の科目に対する確定仕訳明細が、そのまま未消込明細になる。識別子は仕訳明細の `LineRef` とする（FR-OPN-001, FR-JNL-012）。

```haskell
data OpenItem = OpenItem
  { line :: LineRef, account :: Id 'KAccount
  , role :: Origination      -- 明細の貸借が科目の通常残高側（未払金の貸方＝発生）
          | Resolution       -- 反対側（未払金の借方＝支払等の解消）
  , original :: Positive, counterparty :: Maybe (Id 'KCounterparty), dueDate :: Maybe Day
  , accountingDate :: Day }

openItems   :: OpenItemQuery -> AsOf -> BookState -> [OpenItemView]
data OpenItemView = OpenItemView
  { item :: OpenItem, cleared :: Money, remaining :: Money
  , state :: Open | PartiallyCleared | FullyCleared | Reversed
  , clearings :: [Id 'KClearing] }
```

- `cleared` は指定時点で有効な消込の充当額の合計。`remaining = original − cleared`（FR-OPN-003）。
- 状態は未決済・一部決済済み・全額決済済みを区別する（FR-OPN-004）。
- 取消された仕訳の明細と反対仕訳の明細は、どちらも `Reversed` として一覧から除く。両者の元帳上の効果は相殺されるため、補助元帳と元帳の整合は保たれる。
- 発生原因（FR-OPN-002）は明細 → 仕訳 → 会計判断 → 経済的事実 → 証憑の経路（6.13）で得る。
- 解消側の明細の `remaining` が「未充当金額」になる（FR-CLR-007）。決済額を無理に既存債務へ充当しない。

## 6.9.2. Clearing 集約

```haskell
data Clearing = Clearing
  { clearingId :: Id 'KClearing, account :: Id 'KAccount
  , appliedOn :: Day                               -- 消込の適用日（会計日）
  , allocations :: NonEmpty Allocation
  , memo :: Maybe Text
  , replaces :: Maybe (Id 'KClearing)              -- 訂正時の旧消込
  , status :: Active | Cancelled Reason }           -- 記録日時・主体は Tx から

data Allocation = Allocation
  { origination :: LineRef, resolution :: LineRef, amount :: Positive }
```

UC-006（一括決済）の表現：支払明細 P 一件に対し `[(A, P, 300000), (B, P, 200000), (C, P, 50000)]`。多対多（FR-CLR-004）は、複数の Allocation が同じ明細を共有することで表す。

## 6.9.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| C1 | 充当の両明細は確定済み・未取消で、消込の `account` と同じ科目に属し、`origination` は発生側、`resolution` は解消側。異なる科目（異なる業務上の意味）の明細を消し込まない。 | FR-TRC-007, FR-CLR-015 |
| C2 | 各明細について、有効な充当額の合計は当初金額以下（発生側・解消側の両方）。 | FR-CLR-006, INV-006, AC-014 |
| C3 | `appliedOn` は両明細の会計日以降。 | FR-TRC-007 |
| C4 | `appliedOn` は Open な期間に属する（締め済み期間の未消込状態を後から変えない）。 | INV-005, FR-OPN-007 |
| C5 | 取消は `Active` に対してのみ、理由を必須とする。取消は仕訳を作成・変更しない。 | FR-CLR-009, FR-CLR-013, AC-020 |
| C6 | 訂正は「旧消込の取消」と「`replaces` を持つ新しい消込」を同じ Tx で行う。 | FR-CLR-010, AC-019 |
| C7 | 消込は経済的な決済（支払仕訳の転記）とは別の記録であり、消込の記録によって仕訳は生成されない。 | FR-CLR-012, FR-CLR-013 |

取引先の不一致は拒否せず、`Notice` として利用者に示す。

## 6.9.4. 補助元帳と元帳の整合（FR-OPN-008）

`openItem` 科目について、`Σ（発生側 remaining）− Σ（解消側 remaining）` を通常残高側の符号で表したものは元帳残高と一致する。未消込明細はすべての明細から導出されるため構造上一致するが、外部改変を検出するため `CHK-INT-09` で常に検証する。管理対象外の金額は構造上生じない。

## 6.9.5. 集約をまたぐ訂正（J10, FR-CLR-014）

有効な消込がある仕訳の取消は、仕訳集約だけでも消込集約だけでも判断できない、集約をまたぐ整合性規則である。

| 責務 | 配置 |
| --- | --- |
| 有効な消込がある仕訳の取消を禁止する | Domain（仕訳の取消の判断そのものに組み込み、単独の `Reverse` からも迂回できない） |
| 消込を取り消した後に反対仕訳を作れるかを判断する | Domain（ドメインサービス `decideCorrection`） |
| 個々の消込の取消 | Clearing 集約 |
| 反対仕訳の生成 | 仕訳集約 |
| 必要な状態の読込、一連のイベントの原子的な保存 | Application（Correction ハンドラ）／Infrastructure（1 コマンド = 1 Tx） |
| 訂正の経緯の表示 | Query |

```haskell
data CorrectionCommand = ReverseWithClearings EntryId EntryId Day Reason   -- 利用者が明示的に要求したときだけ
data CorrectionEvents = CorrectionEvents { clearingEvents :: [ClearingEvent], journalEvents :: [JournalEvent] }

decideCorrection :: CorrectionContext -> CorrectionCommand -> LedgerState -> ClearingState
                 -> Either [CorrectionError] CorrectionEvents
```

判断の手順：対象仕訳の明細に充当している有効な消込を特定する → 各消込の取消を Clearing の `decide` で検証する → 取消後の仮の状態を作る → 仕訳の取消を仕訳の `decide` で検証する → すべて成功したときだけ全イベントを返す。どれか一つでも失敗すれば何も返さない。

- 単独の取消（`owl reverse JE`）は、有効な消込があれば拒否し、関係する消込と金額を示す。消込も含めて取り消すのは、利用者が明示した場合（`owl reverse JE --cancel-clearings --reason …`）だけで、実行前に取り消す消込・仕訳の一覧を示して確認を得る（UX-010）。
- 一つの消込が対象仕訳と無関係な充当を含む場合も、消込は全体として取り消される。その影響（無関係な充当が外れること）を確認画面と結果に明示する。
- 一つの訂正から生じたイベントは同じ Tx に記録され、Tx（相関 ID）で関連付けられる（9.3）。関連付けのためだけの集約は作らない。
- 集約の統合、Saga、非同期のイベントバスは使わない。

## 6.9.6. 照会

- `openItems`：科目・取引先・期日超過・指定時点で絞り込む（FR-OPN-005, FR-OPN-006, FR-OPN-007）。
- `clearingsOf :: LineRef -> AsOf -> BookState -> [ClearingView]`：発生明細から決済明細、決済明細から発生明細の双方向（FR-CLR-011, AC-015, AC-016）。
- 指定時点（会計日軸）では `appliedOn ≤ 指定日` の消込のみ、記録軸では指定 Tx までに記録され、かつその時点で取り消されていない消込のみを有効とする（FR-OPN-007, FR-GRP-010, AC-018）。
- 消込候補（P1, FR-CLR-008）：6.4.5 と同じ「理由付き候補」の形式で提示し、自動確定しない。

## 6.9.7. テスト観点

- UC-004/005：1,000,000 の発生、600,000 と 400,000 の決済、2027-02-28 時点の残高 400,000（AC-012, AC-017, AC-018）。
- UC-006：一括充当と、支払額を超える充当の拒否（AC-013, AC-014）。
- UC-007：消込の訂正後も旧消込が残り、仕訳件数が変わらない（AC-019, AC-020）。
- 任意の消込・取消の列に対し `0 ≤ remaining ≤ original`（P-03）。
