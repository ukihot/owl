-- | 固定資産の評価の開始（FR-AST-003, FR-AST-004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Asset.EstablishValuation
    ( EstablishValuationRequest (..)
    , EstablishValuationResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (EstimateRequest)


data EstablishValuationRequest = EstablishValuationRequest
    { evResource :: Text
    , evRecognition :: Text
    -- ^ 資産計上の会計判断
    , evAssetAccount :: Text
    , evAccumulatedAccount :: Text
    , evExpenseAccount :: Text
    , evCost :: Integer
    , evEstimate :: EstimateRequest
    , evReason :: Text
    }
    deriving stock (Eq, Show)


data EstablishValuationResponse = EstablishValuationResponse
    { responseValuedResource :: Text
    , responseEstimateDecision :: Text
    -- ^ 見積りを記録した会計判断
    }
    deriving stock (Eq, Show)
