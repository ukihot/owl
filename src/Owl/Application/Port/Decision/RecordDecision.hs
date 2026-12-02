-- | 会計判断の記録（提案と確定を一度に。FR-DEC-001, FR-DEC-004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Decision.RecordDecision
    ( RecordDecisionRequest (..)
    , RecordDecisionResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (DecisionRequest, JournalRequest)


data RecordDecisionRequest = RecordDecisionRequest
    { rdDecision :: DecisionRequest
    , rdJournal :: Maybe JournalRequest
    }
    deriving stock (Eq, Show)


data RecordDecisionResponse = RecordDecisionResponse
    { responseRecordedDecision :: Text
    , responseRecordedEntry :: Maybe Text
    }
    deriving stock (Eq, Show)
