-- | 文言：補助科目の追加（FR-MST-003）。
module Owl.Interface.Catalog.Chart.AddSubaccount
    ( addSubaccountTitle
    , addSubaccountFieldLabel
    , addSubaccountDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Chart.AddSubaccount (AddSubaccountField (..))


addSubaccountTitle :: Language -> Text
addSubaccountTitle = \case
    English -> "Add a sub-account"
    Japanese -> "補助科目の追加"


addSubaccountFieldLabel :: Language -> AddSubaccountField -> Text
addSubaccountFieldLabel = \case
    English -> \case
        AddSubaccountAccount -> "Account"
        AddSubaccountCode -> "Code"
        AddSubaccountName -> "Name"
    Japanese -> \case
        AddSubaccountAccount -> "科目"
        AddSubaccountCode -> "コード"
        AddSubaccountName -> "名称"


addSubaccountDoneText :: Language -> Text -> Text
addSubaccountDoneText = \case
    English -> \x -> "Added sub-account " <> x <> "."
    Japanese -> \x -> "補助科目 " <> x <> " を追加しました。"
