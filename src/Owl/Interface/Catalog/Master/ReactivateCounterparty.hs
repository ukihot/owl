-- | 文言：取引先の使用再開（FR-MST-004 AC-096）。
module Owl.Interface.Catalog.Master.ReactivateCounterparty
    ( reactivateCounterpartyTitle
    , reactivateCounterpartyFieldLabel
    , reactivateCounterpartyDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.ReactivateCounterparty (ReactivateCounterpartyField (..))


reactivateCounterpartyTitle :: Language -> Text
reactivateCounterpartyTitle = \case
    English -> "Use a counterparty again"
    Japanese -> "取引先の使用再開"


reactivateCounterpartyFieldLabel :: Language -> ReactivateCounterpartyField -> Text
reactivateCounterpartyFieldLabel = \case
    English -> \case
        ReactivateCounterpartyCounterparty -> "Counterparty"
        ReactivateCounterpartyReason -> "Reason"
    Japanese -> \case
        ReactivateCounterpartyCounterparty -> "取引先"
        ReactivateCounterpartyReason -> "理由"


reactivateCounterpartyDoneText :: Language -> Text -> Text
reactivateCounterpartyDoneText = \case
    English -> \x -> "Counterparty " <> x <> " is in use again."
    Japanese -> \x -> "取引先 " <> x <> " の使用を再開しました。"
