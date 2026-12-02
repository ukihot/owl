-- | 提案中の会計判断の確定（FR-DEC-004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Decision.ConfirmDecision
    ( ConfirmDecisionRequest (..)
    , ConfirmDecisionResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (JournalRequest)


data ConfirmDecisionRequest = ConfirmDecisionRequest
    { cdDecision :: Text
    , cdJournal :: Maybe JournalRequest
    -- ^ 仕訳を伴う判断では必須（伴わない判断では指定できない）
    }
    deriving stock (Eq, Show)


data ConfirmDecisionResponse = ConfirmDecisionResponse
    { responseConfirmedDecision :: Text
    , responseConfirmedEntry :: Maybe Text
    }
    deriving stock (Eq, Show)
