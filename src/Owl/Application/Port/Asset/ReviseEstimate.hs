-- | 耐用年数・残存価額の見積りの変更（FR-AST-006）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Asset.ReviseEstimate
    ( ReviseEstimateRequest (..)
    , ReviseEstimateResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Port.Resolve.Input (EstimateRequest)


data ReviseEstimateRequest = ReviseEstimateRequest
    { rvResource :: Text
    , rvEffectiveFrom :: Day
    , rvEstimate :: EstimateRequest
    , rvReason :: Text
    }
    deriving stock (Eq, Show)


data ReviseEstimateResponse = ReviseEstimateResponse
    { responseRevisedResource :: Text
    , responseRevisionDecision :: Text
    }
    deriving stock (Eq, Show)
