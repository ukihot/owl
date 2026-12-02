-- | 経済的資源の登録（FR-AST-001）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Asset.RegisterResource
    ( RegisterResourceRequest (..)
    , RegisterResourceResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data RegisterResourceRequest = RegisterResourceRequest
    { rgName :: Text
    , rgAcquiredOn :: Day
    , rgAvailableOn :: Maybe Day
    -- ^ 使用可能日。償却はこの月から始まる
    , rgSerialNumber :: Maybe Text
    , rgFacts :: [Text]
    -- ^ 取得の経済的事実
    }
    deriving stock (Eq, Show)


newtype RegisterResourceResponse = RegisterResourceResponse {responseResource :: Text}
    deriving stock (Eq, Show)
