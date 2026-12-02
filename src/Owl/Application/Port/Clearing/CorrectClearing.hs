-- | 消込の訂正（FR-CLR-010）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Clearing.CorrectClearing
    ( CorrectClearingRequest (..)
    , CorrectClearingResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (ClearingRequest)


data CorrectClearingRequest = CorrectClearingRequest
    { coClearing :: Text
    , coContent :: ClearingRequest
    -- ^ 訂正後の消込の内容
    , coReason :: Text
    }
    deriving stock (Eq, Show)


data CorrectClearingResponse = CorrectClearingResponse
    { responseCorrectedClearing :: Text
    , responseCorrectingClearing :: Text
    -- ^ 訂正後の新しい消込
    }
    deriving stock (Eq, Show)
