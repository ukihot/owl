-- | 確定済みの会計判断の置換え（FR-DEC-006）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Decision.SupersedeDecision
    ( SupersedeDecisionRequest (..)
    , SupersedeDecisionResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (DecisionRequest, JournalRequest)


data SupersedeDecisionRequest = SupersedeDecisionRequest
    { sdOld :: Text
    , sdDecision :: DecisionRequest
    , sdReason :: Text
    , sdJournal :: Maybe JournalRequest
    }
    deriving stock (Eq, Show)


data SupersedeDecisionResponse = SupersedeDecisionResponse
    { responseSupersedingDecision :: Text
    , responseSupersedingEntry :: Maybe Text
    }
    deriving stock (Eq, Show)
