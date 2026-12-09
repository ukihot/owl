-- | 文言：科目の使用停止（FR-ACC-004 AC-096）。
module Owl.Interface.Catalog.Chart.DeactivateAccount
    ( deactivateAccountTitle
    , deactivateAccountFieldLabel
    , deactivateAccountDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Chart.DeactivateAccount (DeactivateAccountField (..))


deactivateAccountTitle :: Language -> Text
deactivateAccountTitle = \case
    English -> "Stop using an account"
    Japanese -> "科目の使用停止"


deactivateAccountFieldLabel :: Language -> DeactivateAccountField -> Text
deactivateAccountFieldLabel = \case
    English -> \case
        DeactivateAccountAccount -> "Account"
        DeactivateAccountReason -> "Reason"
    Japanese -> \case
        DeactivateAccountAccount -> "科目"
        DeactivateAccountReason -> "理由"


deactivateAccountDoneText :: Language -> Text -> Text
deactivateAccountDoneText = \case
    English -> \x -> "Stopped using account " <> x <> "."
    Japanese -> \x -> "科目 " <> x <> " の使用を停止しました。"
