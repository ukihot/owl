# 6.23. Master（拠点・取引先・仕訳辞書）

マスタは帳簿に属する業務データであり、Canonical Store のイベントとして記録し、他の帳簿データと同じ署名・暗号化・同期・復元の対象とする（DEC-007, DEC-033）。端末ごとの言語・テーマ等の利用者設定とは別である。科目マスタは Book の Account 集約（6.1）、補助科目もその配下に置く。本節の Master コンテキストは拠点・取引先・仕訳辞書を扱い、科目を複製して管理しない。

識別子は `OfficeId`・`CounterpartyId`・`JournalTemplateId` とし、表示名・住所・コードを識別子として使わない。変更前後の内容は追記イベントから再現する。変更日時・主体・記録 Tx は Tx ヘッダ、変更理由は各変更イベントに記録する。

## 6.23.1. Office 集約

```haskell
data Office = Office
  { officeId :: Id 'KOffice
  , name :: Text
  , address :: OfficeAddress
  , openedOn :: Day
  , closedOn :: Maybe Day
  , primary :: Bool }

data OfficeAddress = OfficeAddress
  { postalCode :: Maybe Text, addressLines :: NonEmpty Text }
```

`Office` は会計主体（Book の `Entity`）・納税者・Peer・Actor とは別の概念である。`OfficeId` は申告に関わる書類の補助資料から拠点と所在地を追跡するために使う（FR-RUL-007）。出力要求には対象の `OfficeId` を明示し、出力には選んだ Office ID と住所を含める。主たる拠点を初期選択として示すことはできるが、利用者の選択なしに採用せず、要件にない税法上の住所基準も推定しない。

拠点は帳簿作成時に一つ登録し、主たる拠点として初期化する。主たる拠点の切替は、旧拠点の解除と新拠点の指定を一つのコマンド・Tx で行う。閉鎖済みの拠点を主たる拠点にはできない。拠点を閉鎖する場合、同じ Tx で別の開設中拠点を主たる拠点にする。開設中の拠点が一つも残らない閉鎖は拒否する。

拠点群をまたぐ主たる拠点の一意性は Master のドメインサービスが検証する。初回拠点の登録と主たる指定は `CreateBook` の初期化で原子的に行う。主たる拠点を競合する変更が同期で同時に届いた場合、二つを自動で正規の状態にせず既存の分岐・検証手順で扱う。同様に、分岐した Tx が同じマスタ項目（同じ Office・Counterparty・補助科目・仕訳辞書）を変更していれば会計上の競合として自動では統合しない。異なる項目への変更だけなら統合 Tx で自動的に統合する（DEC-033）。

## 6.23.2. Counterparty 集約

```haskell
data Counterparty = Counterparty
  { counterpartyId :: Id 'KCounterparty
  , name :: Text
  , kana :: Maybe Text
  , registrationNumber :: Maybe InvoiceRegistrationNumber
  , roles :: NonEmpty CounterpartyRole
  , status :: Active | Inactive Reason }

data CounterpartyRole = Customer | Supplier | Other
newtype InvoiceRegistrationNumber = InvoiceRegistrationNumber Text
```

`InvoiceRegistrationNumber` は `T` と 13 桁の ASCII 数字だけをスマートコンストラクタで受理する。実在性・取引日における有効性はここでは判定せず、FR-TAX の P1 機能に委ねる。取引先区分は複数を保持できる。

仕訳明細・経済的事実・証憑が取引先を持つ場合、名称の複写ではなく `CounterpartyId` を参照する。名称の抽出値は証憑に記載された原文として別に保持する（6.3.2）。取引先の名称等を変更しても既存の参照 ID は変わらず、変更前の値はイベント履歴・時点照会から確認できる。取引先の未登録が入力中に判明した場合は、入力を中断せず登録操作へ進み、登録した ID を元の入力に戻して参照する。登録・選択は Application のユースケースを通し、Controller は業務規則を持たない。

無効化は削除ではない。無効化後は、新しい事実・証憑・仕訳への参照を拒否するが、過去記録の表示・検索・履歴再現では参照を保持する。取消・訂正が元記録の参照を引き継ぐ場合も ID を保持し、新規取引先を使ったかのように書き換えない。

## 6.23.3. Sub-account（補助科目）

補助科目は独立した Master 項目ではなく、勘定科目の識別子を親とする Account 集約内の子エンティティである（6.1.3）。作成・名称やコードの変更・無効化は必ず Account のメソッドを通す。

```haskell
data Subaccount = Subaccount
  { subaccountId :: Id 'KSubaccount
  , accountId :: Id 'KAccount
  , code :: AccountCode
  , name :: Text
  , counterparty :: Maybe (Id 'KCounterparty)
  , status :: Active | Inactive Reason }

data SubaccountRequirement = Optional | Required
```

補助科目コードの一意性は、無効化済みのものも含めて親勘定科目の内側で検証する。`counterparty` は任意の関連付けであり、明細の取引先を自動設定する規則ではない。勘定科目が補助科目を必須にするかは Account に保持する。

仕訳明細に補助科目があれば、その補助科目の親 `AccountId` が明細の科目と一致しなければならない。必須の勘定科目では補助科目の指定を要する。指定のない明細は `NoSubaccount` として読み取りモデルに含める。残高は確定仕訳明細から導出し、補助科目別残高の合計（`NoSubaccount` を含む）は科目残高と一致する。残高をキャッシュして正本にはしない。

## 6.23.4. JournalTemplate 集約（P1）

```haskell
data JournalTemplate = JournalTemplate
  { templateId :: Id 'KJournalTemplate
  , name :: Text
  , searchTerms :: [Text]
  , description :: Text
  , lines :: NonEmpty TemplateLine
  , status :: Active | Inactive Reason }

data TemplateLine = TemplateLine
  { account :: Id 'KAccount
  , subaccount :: Maybe (Id 'KSubaccount)
  , counterparty :: Maybe (Id 'KCounterparty)
  , side :: Debit | Credit
  , amount :: Maybe Positive }
```

仕訳辞書は入力補助に限る。選択時に内容を新しい編集可能な下書きへコピーし、摘要・明細等は利用者が確認・修正する。選択・展開だけでは `JournalPosted` を生成せず、自動確定しない。展開後の仕訳は辞書 ID に依存せず、辞書の変更・無効化で過去の仕訳や作成済み下書きを変更しない。

名称と摘要は空でなく、検索語は空でなく重複しない（前後の空白と大小の違いは重複とみなす）。明細には借方と貸方の両方があり、全明細の金額が固定のときは型の時点で貸借が合っていなければならない。金額が空欄の明細は記帳のときに入力し、固定した金額も展開のときに上書きできる。空欄のままの明細がある展開は拒否する（下書きの明細には金額が要る）。

明細の参照（転記できる有効な科目、その科目に属する有効な補助科目、補助科目が必須の科目での指定、有効な取引先）は、登録・変更・再開・展開の時点で検証する（MS4）。使えなくなった参照を持つ辞書は、内容を直すまで再開も展開もできない。使用を停止した辞書の内容は訂正できる。

## 6.23.5. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| MS1 | 帳簿作成時に開設中の拠点を一つ登録し、開設中の拠点が存在する間は主たる拠点がちょうど一つ。主たる拠点の切替・閉鎖は一つの Tx で整合させる。 | FR-MST-001, DEC-033 |
| MS2 | 開設日は閉鎖日以前。閉鎖済みの拠点は主たる拠点にできない。 | FR-MST-001 |
| MS3 | 拠点・取引先・補助科目・仕訳辞書の変更理由と変更前後の値はイベント履歴から追跡できる。変更は過去のイベントを変更しない。 | FR-MST-001, FR-MST-003〜005 |
| MS4 | 記録から参照される ID は削除できない。閉鎖・無効化後も既存記録の参照は解決でき、新規利用は拒否する。 | FR-MST-001〜005 |
| MS5 | 補助科目コードは同一勘定科目内で一意。明細の補助科目はその明細の勘定科目に属し、必須設定の勘定科目で欠落しない。 | FR-MST-003 |
| MS6 | 確定仕訳から導出した補助科目別残高（補助科目なしを含む）の合計は科目残高に等しい。残高はイベントから導出する。 | FR-MST-003 |
| MS7 | 適格請求書発行事業者の登録番号は `T` + 13 桁の数字。形式検査は実在性・有効期間の判定を意味しない。 | FR-MST-004 |
| MS8 | 仕訳辞書の展開は編集可能な下書きを作るだけで、利用者の明示的な転記なしに仕訳を確定しない。 | FR-MST-005, DEC-033 |

## 6.23.6. コマンドとイベント

| コマンド | イベント | 内容 |
| --- | --- | --- |
| `CreateBook`（初期拠点を含む） | `BookCreated`, `OfficeRegistered` | 初回拠点を主たる拠点として帳簿と同じ Tx で記録 |
| `RegisterOffice` / `ChangeOffice` | `OfficeRegistered` / `OfficeChanged` | 登録、理由付きの名称・所在地・日付変更 |
| `SetPrimaryOffice { office, reason }` | `PrimaryOfficeChanged` | 旧・新拠点を一つの Tx で切替 |
| `CloseOffice { office, closedOn, reason }` | `OfficeClosed`, `PrimaryOfficeChanged`（必要時） | 閉鎖日を記録。主たる拠点なら同じ Tx で切替 |
| `RegisterCounterparty` / `ChangeCounterparty` | `CounterpartyRegistered` / `CounterpartyChanged` | 登録、理由付き変更 |
| `DeactivateCounterparty` / `ReactivateCounterparty` | `CounterpartyDeactivated` / `CounterpartyReactivated` | 削除せず使用状態を変更 |
| Account の補助科目操作 | `SubaccountAdded`, `SubaccountChanged`, `SubaccountDeactivated`, `SubaccountReactivated`, `SubaccountRequirementChanged` | Account 集約ルートを通じた作成・変更・無効化・再有効化・指定必須設定の変更 |
| `RegisterJournalTemplate` / `ChangeJournalTemplate { reason }` / `DeactivateJournalTemplate { reason }` / `ReactivateJournalTemplate { reason }` | `JournalTemplateRegistered` / `JournalTemplateChanged` / `JournalTemplateDeactivated` / `JournalTemplateReactivated` | P1。辞書内容の履歴を追記。再開時は明細の参照を再検証する。展開は下書きの記録（`JournalDrafted`）だけを生じ、辞書 ID を下書きに残さない（MS8） |

すべてのコマンドで参照先・状態を Domain が検証する。Master の変更と、それを参照する記録の追加が一つのユースケースから生じる場合は、一連のイベントを同一 Tx にして原子的に保存する。Application は読込・呼出し・保存だけを行う。

## 6.23.7. 照会と TUI

| 読み取りモデル | 内容 | 要件 |
| --- | --- | --- |
| `OfficeView` | 開設中・閉鎖済み、主たる拠点、住所、変更履歴 | FR-MST-001 |
| `AccountMasterView` | 会計要素別（資産・負債・純資産・収益・費用。`Equity` は「純資産」と表示）、表示区分・科目コード順の科目と補助科目 | FR-MST-002, FR-MST-003 |
| `SubaccountBalanceView` | 指定時点の補助科目別残高と「補助科目なし」の残高、科目全体との照合 | FR-MST-003 |
| `CounterpartyView` | 指定時点の名称・フリガナ・登録番号・区分・状態・変更履歴・関連取引等 | FR-MST-004 |
| `JournalTemplateView` | 名称・検索語・明細の型・状態 | FR-MST-005（P1） |

`owl master list` と TUI のマスタ画面は、同じ Query の読み取りモデルを使う。取引先詳細からの取引・未消込明細・証憑は、それぞれ Ledger・Clearing・Evidence のイベントを読み取って導出し、Master に残高や取引履歴を重複保存しない。

TUI は拠点・科目・取引先・仕訳辞書を一つの画面のタブで表示する。仕訳辞書のタブでは登録・変更・使用の停止と再開に加え、選んだ辞書を下書きに展開する操作（金額と摘要をその場で修正できる）を受け付ける。展開で作るのは下書きだけで、確定は転記の明示操作で行う（MS8）。`m` を全画面共通のマスタ画面へのキーとし、タブ移動等のキー案内はその画面が実際に受け付けるキー集合から生成する（11.7）。下部案内とキー処理の対応をテストで検証する。プレゼンテーションはマスタの業務規則を持たず、変更操作は Application を経由する。

マスタの画面からは、選んだタブの項目を登録・変更・使用停止する（FR-MST-008）。操作ごとに一つのユースケース（`Command/Master/*`・`Command/Chart/*`）を呼ぶ入力欄を開き、選んだ行の今の値を初期値にする。マスタの項目を受ける入力欄の候補とマスタの参照（FR-MST-007）は、読み取りモデルの `suggestAccounts`（使用中の転記できる科目）・`suggestParents`（集計用の科目）・`suggestCounterparties`・`suggestOffices` から作る。候補は入力の補助で、送信した内容の検証は書き込み側が行う。仕訳辞書の候補は `suggestJournalTemplates`（使用中の辞書のうち、名称か検索語が入力で始まるもの）。

## 6.23.8. テスト観点

- 帳簿作成後に主たる拠点が一つあり、主たる拠点の切替・閉鎖が一つの Tx で成立する（MS1, MS2）。
- 最後の開設中拠点を閉鎖する操作、主たる拠点のない状態、複数の主たる拠点になる状態を拒否する（MS1）。
- 住所・名称を変更しても既存 ID の参照が保たれ、変更前後・理由・Tx を時点指定で確認できる（MS3, MS4）。
- 有効な取引先 ID の登録・変更・無効化・既存参照を検証する。存在しない ID・無効化後の新規参照を拒否し、過去参照は表示できる（MS4）。
- 登録番号形式の境界（`T` + 13 桁、桁不足・過剰、他の接頭辞、非 ASCII 数字）を検証する（MS7）。
- 同じ親の重複コード、別科目の補助科目、必須科目での補助科目なしを拒否し、補助科目なし明細を残高照会に含める（MS5, MS6）。
- 補助科目別残高の合計と科目残高が一致することを、取消・訂正を含むイベント列でも検証する（MS6）。
- 辞書展開後の編集・辞書変更が互いに独立し、利用者が明示的に転記するまで `JournalPosted` が生じないことを検証する（MS8）。
- マスタ変更が Tx として同期・再生されること、異なる変更の履歴を失わないことを検証する（DEC-033）。
- TUI の各マスタタブ・キー案内と実際のキー受理が一致する（AC-097）。
- 候補には使用中の項目だけが出て、選んだ値が欄に入る。マスタの画面の操作が選んだ項目の入力欄を開き、登録した項目を記帳に使える（AC-098, AC-099）。
