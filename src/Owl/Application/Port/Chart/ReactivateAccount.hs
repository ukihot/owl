-- | 勘定科目の再有効化：リクエストとレスポンス（Port）。
module Owl.Application.Port.Chart.ReactivateAccount
    ( ReactivateAccountRequest (..)
    , ReactivateAccountResponse (..)
    )
where

import Data.Text (Text)


data ReactivateAccountRequest = ReactivateAccountRequest
    { rcaCode :: Text
    , rcaReason :: Text
    }
    deriving stock (Eq, Show)


newtype ReactivateAccountResponse = ReactivateAccountResponse {responseReactivatedCode :: Text}
    deriving stock (Eq, Show)
