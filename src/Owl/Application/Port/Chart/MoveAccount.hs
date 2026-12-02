-- | 勘定科目の分類の変更（親の付替え。FR-ACC-003）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Chart.MoveAccount
    ( MoveAccountRequest (..)
    , MoveAccountResponse (..)
    )
where

import Data.Text (Text)


data MoveAccountRequest = MoveAccountRequest
    { maCode :: Text
    , maNewParent :: Text
    , maReason :: Text
    }
    deriving stock (Eq, Show)


newtype MoveAccountResponse = MoveAccountResponse {responseMovedCode :: Text}
    deriving stock (Eq, Show)
