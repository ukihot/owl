-- | 文言：科目の使用再開（FR-ACC-004 AC-096）。
module Owl.Interface.Catalog.Chart.ReactivateAccount
    ( reactivateAccountTitle
    , reactivateAccountFieldLabel
    , reactivateAccountDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Chart.ReactivateAccount (ReactivateAccountField (..))


reactivateAccountTitle :: Language -> Text
reactivateAccountTitle = \case
    English -> "Use an account again"
    Japanese -> "科目の使用再開"


reactivateAccountFieldLabel :: Language -> ReactivateAccountField -> Text
reactivateAccountFieldLabel = \case
    English -> \case
        ReactivateAccountAccount -> "Account"
        ReactivateAccountReason -> "Reason"
    Japanese -> \case
        ReactivateAccountAccount -> "科目"
        ReactivateAccountReason -> "理由"


reactivateAccountDoneText :: Language -> Text -> Text
reactivateAccountDoneText = \case
    English -> \x -> "Account " <> x <> " is in use again."
    Japanese -> \x -> "科目 " <> x <> " の使用を再開しました。"
