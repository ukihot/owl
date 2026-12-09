-- | 文言：マスタ画面（設計書 11.7、FR-MST-006）。
module Owl.Interface.Catalog.Master.MasterList
    ( MasterText (..)
    , masterText
    , indentBy
    , listed
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Domain.Book.Account (AccountType (..))
import Owl.Domain.Counterparty (CounterpartyRole (..))
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.MasterList (MasterTab (..))


data MasterText
    = MasterTitle
    | TabName MasterTab
    | ElementName AccountType
    | -- 列の見出し
      CodeColumn
    | NameColumn
    | KindColumn
    | SubaccountColumn
    | StatusColumn
    | OpenedColumn
    | ClosedColumn
    | PrimaryColumn
    | KanaColumn
    | RegistrationColumn
    | RolesColumn
    | -- 値
      SummaryKind
    | PostableKind
    | SubaccountKind
    | SubaccountRequired
    | SubaccountOptional
    | ActiveStatus
    | InactiveStatus
    | PrimaryMark
    | RoleName CounterpartyRole
    | NoValue
    | -- 空の一覧
      NoCounterpartiesYet
    | NoOfficesYet
    | NoAccountsYet
    | TemplatesUnavailable
    deriving stock (Eq, Show)


masterText :: Language -> MasterText -> Text
masterText = \case
    English -> \case
        MasterTitle -> " Master data "
        TabName OfficesTab -> "Offices"
        TabName AccountsTab -> "Accounts"
        TabName CounterpartiesTab -> "Counterparties"
        TabName TemplatesTab -> "Journal templates"
        ElementName Asset -> "Assets"
        ElementName Liability -> "Liabilities"
        ElementName Equity -> "Equity"
        ElementName Income -> "Income"
        ElementName Expense -> "Expenses"
        CodeColumn -> "Code"
        NameColumn -> "Name"
        KindColumn -> "Kind"
        SubaccountColumn -> "Sub-accounts"
        StatusColumn -> "Status"
        OpenedColumn -> "Opened"
        ClosedColumn -> "Closed"
        PrimaryColumn -> "Primary"
        KanaColumn -> "Reading"
        RegistrationColumn -> "Invoice registration"
        RolesColumn -> "Roles"
        SummaryKind -> "summary"
        PostableKind -> "postable"
        SubaccountKind -> "sub-account"
        SubaccountRequired -> "required"
        SubaccountOptional -> "optional"
        ActiveStatus -> "active"
        InactiveStatus -> "inactive"
        PrimaryMark -> "primary"
        RoleName Customer -> "customer"
        RoleName Supplier -> "supplier"
        RoleName Other -> "other"
        NoValue -> "—"
        NoCounterpartiesYet -> "No counterparties yet."
        NoOfficesYet -> "No offices yet."
        NoAccountsYet -> "No accounts yet."
        TemplatesUnavailable -> "Journal templates are not available yet."
    Japanese -> \case
        MasterTitle -> " マスタ "
        TabName OfficesTab -> "部署"
        TabName AccountsTab -> "科目"
        TabName CounterpartiesTab -> "取引先"
        TabName TemplatesTab -> "仕訳辞書"
        ElementName Asset -> "資産"
        ElementName Liability -> "負債"
        ElementName Equity -> "資本"
        ElementName Income -> "収益"
        ElementName Expense -> "費用"
        CodeColumn -> "コード"
        NameColumn -> "名称"
        KindColumn -> "区分"
        SubaccountColumn -> "補助科目"
        StatusColumn -> "状態"
        OpenedColumn -> "開設日"
        ClosedColumn -> "閉鎖日"
        PrimaryColumn -> "主たる部署"
        KanaColumn -> "読み"
        RegistrationColumn -> "登録番号"
        RolesColumn -> "取引の区分"
        SummaryKind -> "集計"
        PostableKind -> "転記"
        SubaccountKind -> "補助科目"
        SubaccountRequired -> "必須"
        SubaccountOptional -> "任意"
        ActiveStatus -> "有効"
        InactiveStatus -> "無効"
        PrimaryMark -> "主"
        RoleName Customer -> "得意先"
        RoleName Supplier -> "仕入先"
        RoleName Other -> "その他"
        NoValue -> "—"
        NoCounterpartiesYet -> "取引先はまだありません。"
        NoOfficesYet -> "部署はまだありません。"
        NoAccountsYet -> "科目はまだありません。"
        TemplatesUnavailable -> "仕訳辞書はまだ使えません。"


-- | 科目表の階層の字下げ（1 段に 2 文字）。
indentBy :: Int -> Text -> Text
indentBy depth t = T.replicate (2 * depth) " " <> t


-- | 一つの欄に並べる複数の値（取引の区分など）。
listed :: Language -> [Text] -> Text
listed = \case
    English -> T.intercalate ", "
    Japanese -> T.intercalate "・"
