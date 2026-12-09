-- | 文言：補助科目の使用停止（FR-MST-003 AC-096）。
module Owl.Interface.Catalog.Chart.DeactivateSubaccount
    ( deactivateSubaccountTitle
    , deactivateSubaccountFieldLabel
    , deactivateSubaccountDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Chart.DeactivateSubaccount (DeactivateSubaccountField (..))


deactivateSubaccountTitle :: Language -> Text
deactivateSubaccountTitle = \case
    English -> "Stop using a sub-account"
    Japanese -> "補助科目の使用停止"


deactivateSubaccountFieldLabel :: Language -> DeactivateSubaccountField -> Text
deactivateSubaccountFieldLabel = \case
    English -> \case
        DeactivateSubaccountAccount -> "Account"
        DeactivateSubaccountCode -> "Sub-account"
        DeactivateSubaccountReason -> "Reason"
    Japanese -> \case
        DeactivateSubaccountAccount -> "科目"
        DeactivateSubaccountCode -> "補助科目"
        DeactivateSubaccountReason -> "理由"


deactivateSubaccountDoneText :: Language -> Text -> Text
deactivateSubaccountDoneText = \case
    English -> \x -> "Stopped using sub-account " <> x <> "."
    Japanese -> \x -> "補助科目 " <> x <> " の使用を停止しました。"
