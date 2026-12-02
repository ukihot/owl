-- | 消込の取消（FR-CLR-009）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Clearing.CancelClearing
    ( CancelClearingRequest (..)
    , CancelClearingResponse (..)
    )
where

import Data.Text (Text)


data CancelClearingRequest = CancelClearingRequest
    { ccClearing :: Text
    , ccReason :: Text
    }
    deriving stock (Eq, Show)


newtype CancelClearingResponse = CancelClearingResponse {responseCancelledClearing :: Text}
    deriving stock (Eq, Show)
