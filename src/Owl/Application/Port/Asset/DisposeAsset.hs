-- | 固定資産の売却・除却（FR-AST-007）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Asset.DisposeAsset
    ( DisposeAssetRequest (..)
    , DisposeAssetResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data DisposeAssetRequest = DisposeAssetRequest
    { dsResource :: Text
    , dsFact :: Text
    -- ^ 処分の経済的事実
    , dsDate :: Day
    , dsProceeds :: Integer
    , dsCashAccount :: Text
    , dsGainAccount :: Text
    , dsLossAccount :: Text
    , dsReason :: Text
    , dsPost :: Bool
    }
    deriving stock (Eq, Show)


data DisposeAssetResponse = DisposeAssetResponse
    { responseDisposedResource :: Text
    , responseDisposalDecision :: Text
    , responseDisposalEntry :: Text
    }
    deriving stock (Eq, Show)
