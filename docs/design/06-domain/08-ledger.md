# 6.8. Ledger（仕訳・元帳）

## 6.8.1. JournalEntry 集約

```haskell
data JournalEntry = JournalEntry
  { entryId :: Id 'KJournal
  , kind :: Regular | Opening | ClosingAdjustment | Reversal   -- ClosingAdjustment：決算整理（償却・処分）。訂正・差額修正は種類ではなく由来で表す
  , accountingDate :: Day                        -- 会計日
  , description :: Text
  , lines :: NonEmpty JournalLine
  , origin :: Origin
  , postingKey :: Maybe PostingKey
  , reversal :: Maybe ReversalPlan               -- 翌期首の自動逆仕訳の予定（P1、6.24.4）
  , status :: Draft | Posted }                   -- 転記日時・主体は転記 Tx のヘッダから（FR-JNL-014）

data JournalLine = JournalLine
  { lineNo :: Int, account :: Id 'KAccount, subaccount :: Maybe (Id 'KSubaccount)
  , side :: Debit | Credit
  , amount :: Positive
  , tags :: LineTags                             -- 拠点・部門・分析軸（P1、6.24.1）。既定は未割当
  , counterparty :: Maybe (Id 'KCounterparty), dueDate :: Maybe Day, memo :: Maybe Text
  , resource :: Maybe (Id 'KResource) }          -- 固定資産台帳との結び付き（6.15）

data Origin
  = FromDecisions (NonEmpty (Id 'KDecision))     -- 判断から生成
  | Manual Reason [EntityRef]                    -- 手動仕訳。関連情報を任意で参照（FR-JNL-009）
  | ReversalOf (Id 'KJournal) Reason
  | CorrectionOf (Id 'KJournal) Reason (NonEmpty (Id 'KDecision))   -- 訂正（グループ全体を取り消して正しい仕訳を記録）
  | AdjustmentOf (Id 'KJournal) (NonEmpty (Id 'KDecision))          -- 差額修正（元の仕訳を残し差額だけを記録）
  | OpeningBalance                               -- 期首残高（証憑要求の対象）
```

確定仕訳は `Posted` 状態の `JournalEntry` であり、確定仕訳を作る関数は `post`（Posting モジュール）のみとする。

```haskell
post :: Period.State -> Account.State -> Ledger.State -> JournalEntry
     -> Either PostingError PostedEntry          -- PostedEntry の構成子は非公開
```

## 6.8.2. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| J1 | 確定仕訳は借方合計 = 貸方合計。 | FR-JNL-003, INV-001, AC-003 |
| J2 | 借方明細と貸方明細がそれぞれ 1 行以上あり、全明細の金額は正。 | FR-JNL-001, FR-JNL-002, FR-JNL-004 |
| J3 | 全明細の通貨は帳簿の機能通貨。 | FR-JNL-004, INV-017 |
| J4 | 全明細の科目が存在し、転記時点で有効。 | FR-JNL-005, INV-002, AC-004 |
| J5 | 会計日がいずれかの会計年度に属し、その期間が Open。 | FR-JNL-006, INV-005, AC-046 |
| J6 | 確定仕訳を変更・削除するコマンドは存在しない。 | FR-JNL-011, INV-004, AC-031 |
| J7 | 転記キーは、取消されていない確定仕訳の間で一意。 | FR-JNL-013, INV-008 |
| J8 | 取消の対象は確定済みかつ未取消の通常仕訳。取消仕訳そのものは取消できない（再計上は新しい仕訳で行う）。 | FR-COR-006, INV-007 |
| J9 | 取消仕訳は対象仕訳の全明細の貸借を反転したものと完全に一致する（金額・科目・補助科目・取引先・期日）。各明細の分類（`LineTags`：拠点・部門・分析軸）は、取消の時点の割当を引き継ぐ。 | FR-COR-001 |
| J10 | 有効な消込を持つ明細を含む仕訳は取消できない。同じコマンドで消込も取り消す場合（`--cascade`）のみ許可し、影響確認を必須とする。 | FR-CLR-014 |
| J11 | 期首残高仕訳は帳簿の最初の会計年度の初日付で、有効なものは高々一つ。 | FR-BOOK-004 |
| J12 | 下書きは自由に編集・破棄できる。下書きは残高・報告に含めない（`--include-drafts` の試算を除く）。 | 3.5, FR-RPT-012 |
| J13 | 通常の新規転記では、明細の補助科目は明細の勘定科目に属して有効であり、補助科目必須の科目では指定を要する。指定取引先 ID も有効でなければならない。取消・訂正が元明細を再現する場合は、閉鎖・無効化後の ID を置き換えず引き継ぐ。 | FR-MST-003, FR-MST-004 |
| J14 | P1 の明細の分類では、拠点は Office ID が存在し、会計日が開設日以降かつ閉鎖日以前であること。部門・分析軸の値は MG3・MG7（6.24）を満たすこと。取消・訂正は元の明細の分類を引き継ぐ。 | FR-MST-001, FR-MGT-001, FR-MGT-002 |

## 6.8.3. 転記キーと重複転記の防止

| 生成元 | 転記キー |
| --- | --- |
| 会計判断から生成 | `dec:<decisionId>:<n>`（判断ごとの通し番号） |
| 決算整理（P1 の償却等） | `adj:<種別>:<対象>:<期間>`（例：`adj:dep:AST-…:2027-03`） |
| 期首残高 | `opening` |
| 手動仕訳 | なし |

手動仕訳には転記キーがないため、会計日・金額・科目の組が既存の確定仕訳と一致する場合は `E-JNL-009 PossibleDuplicate { entries }` で確認を求め、`acknowledgeDuplicates` に対象を明示した場合のみ転記する（FR-JNL-013：同一性が不明な場合は確認を求める）。

## 6.8.4. 仕訳の状態

FR-JNL-007 の三状態は次のように区別する。「検証済み」は保存する状態ではなく、下書きに対して検証を実行した結果として導出する。

| 表示 | 定義 |
| --- | --- |
| draft (invalid) | `Draft` かつ `validate` が違反を返す |
| draft (valid) | `Draft` かつ `validate` が違反を返さない |
| posted | `Posted` |

```haskell
validate :: BookState -> JournalEntry -> [Violation]   -- post と同じ検証を副作用なしで返す
```

## 6.8.5. 取消と訂正

| コマンド | 内容 | 要件 |
| --- | --- | --- |
| `Reverse { entry, date, reason }` | 反対仕訳を作成・転記する。`ReversalOf` を持つ。有効な差額修正を持つ仕訳は拒否する（K4） | FR-COR-001, FR-COR-003, AC-032 |
| `Correct { reversals, entry, draft }` | 訂正グループ全体の反対仕訳と訂正仕訳を同じ判断で作成・転記する。訂正仕訳は `CorrectionOf` を持つ。判断（`Amends`）からだけ生成する | FR-COR-002, FR-COR-011 |
| `Adjust { entry, draft }` | 差額だけの仕訳を作成・転記する。`AdjustmentOf` を持つ。判断（`Amends`）からだけ生成する | FR-COR-011 |

訂正方式の不変条件（K1〜K11）、訂正の連鎖、当期訂正と再開訂正の区別は 6.17.6 に定める。

締め済み期間に属する仕訳の取消・訂正（FR-COR-009）：

- 反対仕訳・訂正仕訳の会計日は Open な期間でなければならない（J5）。
- 対象が締め済み期間にある場合、利用者は次のいずれかを選ぶ。
  1. **当期での訂正**：会計日を最初の Open 期間とし、仕訳に「前期間の訂正（対象期間）」を表示する。締め済み期間の確定状態は変わらない。
  2. **期間の再開**：期間を再開（6.11）してから当該期間内で訂正し、再度締める。
- いずれを選ぶかは CLI が両方の方法と影響を示し、利用者の明示的な指定を要する（`--date` または事前の `owl period reopen`）。

## 6.8.6. 元帳の照会

残高は保存しない。確定仕訳明細の畳み込みで毎回計算する（FR-LDG-005, DR-032）。

```haskell
balance      :: Id 'KAccount -> AsOf -> BookState -> Balance
ledgerOf     :: Id 'KAccount -> DateRange -> BookState -> [LedgerRow]   -- 増減と累計（FR-LDG-001, FR-RPT-002）
contributors :: Id 'KAccount -> AsOf -> BookState -> [(LineRef, Money)]  -- 残高の構成（FR-LDG-003）

data AsOf = AsOf { accountingDate :: Day, recordedAt :: TxRef }   -- 二つの時間軸（6.14.3）
data Balance = Balance { debit :: Money, credit :: Money, net :: Money, normalSide :: Side }
```

補助情報（FR-LDG-006）：仕訳明細の取引先（Counterparty ID）・補助科目、未消込明細（6.9）、経済的資源（6.15）で集計する照会を提供する。補助科目別残高には補助科目なしの明細も含め、合計を科目残高と照合する（6.23.3）。

## 6.8.7. 期首残高（FR-BOOK-004）

- 期首残高は `OpeningBalance` を由来とする一つの仕訳として登録する。差額がある場合は登録できない（J1）。
- 未消込明細管理の科目（未払金等）の期首残高は、取引先・期日を付けた明細ごとに登録でき、それぞれが未消込明細になる。
- 根拠資料は証憑として関連付ける。根拠がない場合は `Missing` として表示される（6.3.3）。
- 過去の個別取引を生成しない。

## 6.8.8. テスト観点

- 貸借不一致・通貨不一致・無効科目・締め済み期間・年度外日付の転記拒否（J1〜J5）。
- 二重取消の拒否（J8, 23.2）、取消後の純増減ゼロ（P-02, AC-032）。
- 同一判断からの再生成が転記キーで拒否される（J7, P-04）。
- 消込済み明細を含む仕訳の取消拒否と、`--cascade` による消込取消を含む取消（J10）。
