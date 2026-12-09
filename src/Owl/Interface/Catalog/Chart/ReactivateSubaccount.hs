-- | 文言：補助科目の使用再開（FR-MST-003 AC-096）。
module Owl.Interface.Catalog.Chart.ReactivateSubaccount
    ( reactivateSubaccountTitle
    , reactivateSubaccountFieldLabel
    , reactivateSubaccountDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Chart.ReactivateSubaccount (ReactivateSubaccountField (..))


reactivateSubaccountTitle :: Language -> Text
reactivateSubaccountTitle = \case
    English -> "Use a sub-account again"
    Japanese -> "補助科目の使用再開"


reactivateSubaccountFieldLabel :: Language -> ReactivateSubaccountField -> Text
reactivateSubaccountFieldLabel = \case
    English -> \case
        ReactivateSubaccountAccount -> "Account"
        ReactivateSubaccountCode -> "Sub-account"
        ReactivateSubaccountReason -> "Reason"
    Japanese -> \case
        ReactivateSubaccountAccount -> "科目"
        ReactivateSubaccountCode -> "補助科目"
        ReactivateSubaccountReason -> "理由"


reactivateSubaccountDoneText :: Language -> Text -> Text
reactivateSubaccountDoneText = \case
    English -> \x -> "Sub-account " <> x <> " is in use again."
    Japanese -> \x -> "補助科目 " <> x <> " の使用を再開しました。"
