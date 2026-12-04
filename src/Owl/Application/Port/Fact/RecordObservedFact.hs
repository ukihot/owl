-- | 観測情報に基づく経済的事実の記録（FR-EVT-001, FR-IMP-009）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Fact.RecordObservedFact
    ( RecordObservedFactRequest (..)
    , RecordObservedFactResponse (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Port.Resolve.Input (FactContentRequest)


data RecordObservedFactRequest = RecordObservedFactRequest
    { roKnownOn :: Maybe Day
    , roObservations :: NonEmpty Text
    , roContent :: FactContentRequest
    , roReason :: Text
    -- ^ 観測情報がこの事実を表すと判断した理由
    }
    deriving stock (Eq, Show)


newtype RecordObservedFactResponse = RecordObservedFactResponse {responseObservedFact :: Text}
    deriving stock (Eq, Show)
