-- | 会計判断の提案（FR-DEC-001）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Decision.ProposeDecision
    ( ProposeDecisionRequest (..)
    , ProposeDecisionResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (DecisionRequest)


data ProposeDecisionRequest = ProposeDecisionRequest
    { pdDecision :: DecisionRequest
    }
    deriving stock (Eq, Show)


newtype ProposeDecisionResponse = ProposeDecisionResponse {responseProposedDecision :: Text}
    deriving stock (Eq, Show)
