-- | 文言：科目の変更（FR-ACC-003 FR-MST-002）。
module Owl.Interface.Catalog.Chart.RenameAccount
    ( renameAccountTitle
    , renameAccountFieldLabel
    , renameAccountDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Chart.RenameAccount (RenameAccountField (..))


renameAccountTitle :: Language -> Text
renameAccountTitle = \case
    English -> "Change an account"
    Japanese -> "科目の変更"


renameAccountFieldLabel :: Language -> RenameAccountField -> Text
renameAccountFieldLabel = \case
    English -> \case
        RenameAccountAccount -> "Account"
        RenameAccountNewCode -> "Code"
        RenameAccountNewName -> "Name"
        RenameAccountReason -> "Reason"
    Japanese -> \case
        RenameAccountAccount -> "科目"
        RenameAccountNewCode -> "コード"
        RenameAccountNewName -> "名称"
        RenameAccountReason -> "理由"


renameAccountDoneText :: Language -> Text -> Text
renameAccountDoneText = \case
    English -> \x -> "Changed account " <> x <> "."
    Japanese -> \x -> "科目 " <> x <> " を変更しました。"
