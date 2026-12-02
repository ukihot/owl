-- | 証憑不要・取得不能の宣言の撤回（FR-EVD-007）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Evidence.RevokeWaiver
    ( RevokeWaiverRequest (..)
    , RevokeWaiverResponse (..)
    )
where

import Data.Text (Text)


data RevokeWaiverRequest = RevokeWaiverRequest
    { rwWaiver :: Text
    , rwReason :: Text
    }
    deriving stock (Eq, Show)


newtype RevokeWaiverResponse = RevokeWaiverResponse {responseRevokedWaiver :: Text}
    deriving stock (Eq, Show)
