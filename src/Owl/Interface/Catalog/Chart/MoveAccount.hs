-- | 文言：科目の移動（FR-ACC-003 FR-MST-002）。
module Owl.Interface.Catalog.Chart.MoveAccount
    ( moveAccountTitle
    , moveAccountFieldLabel
    , moveAccountDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Chart.MoveAccount (MoveAccountField (..))


moveAccountTitle :: Language -> Text
moveAccountTitle = \case
    English -> "Move an account"
    Japanese -> "科目の移動"


moveAccountFieldLabel :: Language -> MoveAccountField -> Text
moveAccountFieldLabel = \case
    English -> \case
        MoveAccountAccount -> "Account"
        MoveAccountNewParent -> "New parent (summary account code)"
        MoveAccountReason -> "Reason"
    Japanese -> \case
        MoveAccountAccount -> "科目"
        MoveAccountNewParent -> "新しい親の科目（集計用の科目のコード）"
        MoveAccountReason -> "理由"


moveAccountDoneText :: Language -> Text -> Text
moveAccountDoneText = \case
    English -> \x -> "Moved account " <> x <> "."
    Japanese -> \x -> "科目 " <> x <> " を移動しました。"
