-- | 文言：補助科目の変更（FR-MST-003）。
module Owl.Interface.Catalog.Chart.ChangeSubaccount
    ( changeSubaccountTitle
    , changeSubaccountFieldLabel
    , changeSubaccountDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Chart.ChangeSubaccount (ChangeSubaccountField (..))


changeSubaccountTitle :: Language -> Text
changeSubaccountTitle = \case
    English -> "Change a sub-account"
    Japanese -> "補助科目の変更"


changeSubaccountFieldLabel :: Language -> ChangeSubaccountField -> Text
changeSubaccountFieldLabel = \case
    English -> \case
        ChangeSubaccountAccount -> "Account"
        ChangeSubaccountCode -> "Sub-account"
        ChangeSubaccountNewCode -> "Code"
        ChangeSubaccountNewName -> "Name"
        ChangeSubaccountReason -> "Reason"
    Japanese -> \case
        ChangeSubaccountAccount -> "科目"
        ChangeSubaccountCode -> "補助科目"
        ChangeSubaccountNewCode -> "コード"
        ChangeSubaccountNewName -> "名称"
        ChangeSubaccountReason -> "理由"


changeSubaccountDoneText :: Language -> Text -> Text
changeSubaccountDoneText = \case
    English -> \x -> "Changed sub-account " <> x <> "."
    Japanese -> \x -> "補助科目 " <> x <> " を変更しました。"
