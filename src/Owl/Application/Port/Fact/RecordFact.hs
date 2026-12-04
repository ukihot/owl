-- | 経済的事実の手入力による記録（FR-EVT-001, FR-EVT-003）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Fact.RecordFact
    ( RecordFactRequest (..)
    , RecordFactResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Port.Resolve.Input (FactContentRequest)
import Owl.Domain.Fact (InitialFactStatus)


data RecordFactRequest = RecordFactRequest
    { rfKnownOn :: Maybe Day
    , rfContent :: FactContentRequest
    , rfStatus :: InitialFactStatus
    , rfReason :: Text
    -- ^ 手入力で記録する理由
    }
    deriving stock (Eq, Show)


newtype RecordFactResponse = RecordFactResponse {responseRecordedFact :: Text}
    deriving stock (Eq, Show)
