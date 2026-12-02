-- | 経済的資源の使用開始（FR-AST-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Asset.MarkAvailable
    ( MarkAvailableRequest (..)
    , MarkAvailableResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data MarkAvailableRequest = MarkAvailableRequest
    { avResource :: Text
    , avDate :: Day
    , avReason :: Text
    }
    deriving stock (Eq, Show)


newtype MarkAvailableResponse = MarkAvailableResponse {responseAvailableResource :: Text}
    deriving stock (Eq, Show)
