-- | 消込の記録（FR-CLR-001〜004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Clearing.RecordClearing
    ( RecordClearingRequest
    , ClearingRequest (..)
    , AllocationRequest (..)
    , RecordClearingResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (AllocationRequest (..), ClearingRequest (..))


-- | 消込の内容。訂正（CorrectClearing）と同じ形を使う。
type RecordClearingRequest = ClearingRequest


newtype RecordClearingResponse = RecordClearingResponse {responseClearing :: Text}
    deriving stock (Eq, Show)
