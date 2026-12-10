# 6.1. Book（帳簿・勘定科目）

## 6.1.1. Book 集約

```haskell
data Book = Book
  { bookId :: Id 'KBook, name :: Text
  , entity :: Entity                  -- 会計主体名と種別（SoleProprietor | Corporation | Individual）
  , functionalCurrency :: Currency
  , defaultPolicy :: PolicyId
  , settings :: Map SettingKey SettingValue }   -- 変更は履歴付き（イベント列が履歴）
```

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| B1 | 帳簿 ID は作成時に決まり、すべての Tx ファイルに記録される。他の帳簿 ID を持つ Tx は読込時に拒否する。 | FR-BOOK-002, INV-016 |
| B2 | 機能通貨は最初の転記以降に変更できない。 | FR-BOOK-003 |
| B3 | 会計処理に影響する設定の変更は理由を必須とし、変更前後の値と記録日時をイベントとして残す。過去の確定記録・確定報告は再計算しない。 | FR-BOOK-003 |
| B4 | 帳簿作成時に初回拠点を主たる拠点として同じ Tx に記録する。 | FR-MST-001, DEC-033 |

コマンド：`CreateBook`（帳簿、初回拠点、会計年度、月次期間、標準勘定科目、既定方針を一つの Tx で作成）、`ChangeBookSetting { key, value, reason }`。

## 6.1.2. Account 集約

勘定科目は、IFRS の財務諸表の要素を根とする木構造とする（DEC-010）。

```
要素（根・集計）        資産 / 負債 / 純資産 / 収益 / 費用
  └ 表示区分（集計）    流動資産、営業債権及びその他の債権、有形固定資産 …
      └ 転記科目（葉）  普通預金、売掛金、工具器具備品 …
```

```haskell
data Account = Account
  { accountId :: Id 'KAccount, code :: AccountCode, name :: Text
  , element :: Element                  -- Asset | Liability | NetAssets | Income | Expense。根で決まり子は継承
  , parent :: Maybe (Id 'KAccount)      -- 根以外は必須
  , postable :: Bool                    -- 転記科目（葉）か、集計科目か
  , contra :: Bool                      -- 控除科目（減価償却累計額、事業主貸）
  , openItem :: Bool                    -- 未消込明細として管理する（売掛金・未払金等）
  , reconcilable :: Bool                -- 外部明細と照合する（預金等）
  , status :: Active | Inactive Reason }

normalSide :: Account -> Side          -- element と contra から導出。保存しない
```

財務報告上の分類（FR-ACC-001）は、転記科目が属する集計科目で表す。分類を変えることは親を付け替えることである。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| A1 | 科目コードは帳簿内で一意（無効化済み科目を含む）。 | FR-ACC-001 |
| A2 | 根は 5 つの要素だけで、それ以外の科目は親を持つ。親子関係は循環せず、子の `element` は親と一致する。 | FR-ACC-001, FR-ACC-002 |
| A3 | 明細を持てるのは `postable` な科目だけ。子を持つ科目は `postable` にできない。 | FR-JNL-005 |
| A4 | 仕訳から参照されるのは `accountId` であり、名称・コードの変更や親の付替えは過去の仕訳の参照を変えない。 | FR-ACC-003 |
| A5 | 確定仕訳から参照された科目の `element`・`contra`・`postable` は変更できない（残高の意味が変わるため）。親の付替え（分類の変更）は、同じ要素の中で理由を付けて行える。要素を変えたい場合は、新しい科目の作成と振替仕訳を案内する。 | FR-ACC-003 |
| A6 | 削除コマンドは存在しない。無効化のみ可能。残高が 0 でない科目、未消込明細が残る科目は無効化できない。 | FR-ACC-004 |
| A7 | `openItem` は未消込明細が残っている間は解除できない。 | FR-OPN-008 |

コマンド：`AddAccount`、`RenameAccount { reason }`、`MoveAccount { parent, reason }`、`DeactivateAccount { reason }`、`ReactivateAccount { reason }`。

親の付替えは以後に計算する報告に反映される。確定報告は当時の計算結果を保存しているため変わらない（6.12.3）。

照会：`accountSummary :: Id 'KAccount -> Day -> BookState -> AccountSummary`。現在残高、指定日残高、構成仕訳、増減、関連する経済的事実・会計判断、未消込明細を返す（FR-ACC-005）。実体は Ledger・Clearing・Traceability の照会の組合せである。集計科目を指定した場合は、配下の転記科目の合計を返す。

## 6.1.3. 補助科目（Subaccount）

補助科目は独立した集約ではなく、親の `Account` 集約の子エンティティとする。`Account` の構成子は非公開とし、補助科目の追加・変更・無効化と指定必須設定の変更は Account のメソッドを通す（6.23.3）。

```haskell
data Account = Account
  { accountId :: Id 'KAccount, code :: AccountCode, name :: Text
  , element :: Element, parent :: Maybe (Id 'KAccount)
  , postable :: Bool, contra :: Bool, openItem :: Bool, reconcilable :: Bool
  , status :: Active | Inactive Reason
  , subaccounts :: Map (Id 'KSubaccount) Subaccount
  , subaccountRequirement :: SubaccountRequirement
  , axisRequirements :: Map Axis AxisRequirement }   -- 分析軸ごとの割当の要否（P1、6.24.1）。既定は Optional
```

`Subaccount` は識別子・親科目・親の中で一意なコード・名称・任意の取引先 ID・状態を持つ。補助科目 ID は帳簿内で不変であり、名称・コードの変更は既存明細の参照を変えない。記録から参照された補助科目も削除せず無効化する。

補助科目の指定必須は転記時点で検証する。設定変更は理由付きイベントに記録し、過去の明細に遡及適用しない。補助科目別残高は Ledger の明細から導出し、「補助科目なし」を含む合計が科目残高と一致する（6.23.3）。

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| A8 | 補助科目コードは同一親科目内で一意。子の生成・変更・無効化は親 Account 経由に限る。 | FR-MST-003 |
| A9 | 転記時、補助科目が指定された明細の親科目は明細の科目と一致し、指定必須科目で補助科目がない明細は拒否する。 | FR-MST-003 |
| A10 | 補助科目別残高（補助科目なしを含む）は科目残高と一致し、残高は保存しない。 | FR-MST-003 |

コマンド：`AddSubaccount`、`ChangeSubaccount { reason }`、`DeactivateSubaccount { reason }`、`ReactivateSubaccount { reason }`、`SetSubaccountRequirement { requirement, reason }`。

## 6.1.4. テスト観点

- 名称変更後も過去仕訳が同じ科目を参照し、残高が変わらない（FR-ACC-003）。
- 無効化した科目への転記が `E-JNL-004` で拒否される（FR-JNL-005, AC-004）。
- 残高のある科目の無効化が拒否される（A6）。
- 集計科目への転記が拒否される（A3）。親の付替え後、報告の表示行だけが変わり残高は変わらない（A4, A5）。
- 異なる帳簿 ID の Tx を含む帳簿の読込が拒否される（B1, INV-016）。
- 他科目の補助科目・同一親で重複するコード・指定必須科目の指定漏れが拒否される。補助科目を無効化しても過去明細の参照は保たれる（A8, A9）。
- 補助科目なしを含む補助科目別残高の合計が科目残高に等しい（A10, AC-094）。
