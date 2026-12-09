-- | 文言：科目の追加（FR-ACC-001 FR-MST-002）。
module Owl.Interface.Catalog.Chart.AddAccount
    ( addAccountTitle
    , addAccountFieldLabel
    , addAccountDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Chart.AddAccount (AddAccountField (..))


addAccountTitle :: Language -> Text
addAccountTitle = \case
    English -> "Add an account"
    Japanese -> "科目の追加"


addAccountFieldLabel :: Language -> AddAccountField -> Text
addAccountFieldLabel = \case
    English -> \case
        AddAccountCode -> "Code"
        AddAccountName -> "Name"
        AddAccountParent -> "Parent (summary account code)"
        AddAccountPostable -> "Postable"
        AddAccountContra -> "Contra account"
        AddAccountOpenItem -> "Track open items"
        AddAccountReconcilable -> "Reconcile with statements"
    Japanese -> \case
        AddAccountCode -> "コード"
        AddAccountName -> "名称"
        AddAccountParent -> "親の科目（集計用の科目のコード）"
        AddAccountPostable -> "転記できる"
        AddAccountContra -> "評価勘定"
        AddAccountOpenItem -> "未消込を管理する"
        AddAccountReconcilable -> "明細と照合する"


addAccountDoneText :: Language -> Text -> Text
addAccountDoneText = \case
    English -> \x -> "Added account " <> x <> "."
    Japanese -> \x -> "科目 " <> x <> " を追加しました。"
