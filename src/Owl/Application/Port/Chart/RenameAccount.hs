-- | 勘定科目の名称・コードの変更（FR-ACC-003）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Chart.RenameAccount
    ( RenameAccountRequest (..)
    , RenameAccountResponse (..)
    )
where

import Data.Text (Text)


data RenameAccountRequest = RenameAccountRequest
    { raCode :: Text
    , raNewCode :: Text
    , raNewName :: Text
    , raReason :: Text
    }
    deriving stock (Eq, Show)


newtype RenameAccountResponse = RenameAccountResponse {responseRenamedCode :: Text}
    deriving stock (Eq, Show)
