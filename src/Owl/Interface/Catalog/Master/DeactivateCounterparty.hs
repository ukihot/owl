-- | 文言：取引先の使用停止（FR-MST-004 AC-096）。
module Owl.Interface.Catalog.Master.DeactivateCounterparty
    ( deactivateCounterpartyTitle
    , deactivateCounterpartyFieldLabel
    , deactivateCounterpartyDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.DeactivateCounterparty (DeactivateCounterpartyField (..))


deactivateCounterpartyTitle :: Language -> Text
deactivateCounterpartyTitle = \case
    English -> "Stop using a counterparty"
    Japanese -> "取引先の使用停止"


deactivateCounterpartyFieldLabel :: Language -> DeactivateCounterpartyField -> Text
deactivateCounterpartyFieldLabel = \case
    English -> \case
        DeactivateCounterpartyCounterparty -> "Counterparty"
        DeactivateCounterpartyReason -> "Reason"
    Japanese -> \case
        DeactivateCounterpartyCounterparty -> "取引先"
        DeactivateCounterpartyReason -> "理由"


deactivateCounterpartyDoneText :: Language -> Text -> Text
deactivateCounterpartyDoneText = \case
    English -> \x -> "Stopped using counterparty " <> x <> "."
    Japanese -> \x -> "取引先 " <> x <> " の使用を停止しました。"
