-- | 勘定科目の無効化（FR-ACC-004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Chart.DeactivateAccount
    ( DeactivateAccountRequest (..)
    , DeactivateAccountResponse (..)
    )
where

import Data.Text (Text)


data DeactivateAccountRequest = DeactivateAccountRequest
    { daCode :: Text
    , daReason :: Text
    }
    deriving stock (Eq, Show)


newtype DeactivateAccountResponse = DeactivateAccountResponse {responseDeactivatedCode :: Text}
    deriving stock (Eq, Show)
