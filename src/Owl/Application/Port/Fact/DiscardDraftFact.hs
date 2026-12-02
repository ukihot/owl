-- | 下書きの経済的事実の破棄（FR-EVT-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Fact.DiscardDraftFact
    ( DiscardDraftFactRequest (..)
    , DiscardDraftFactResponse (..)
    )
where

import Data.Text (Text)


data DiscardDraftFactRequest = DiscardDraftFactRequest
    { ddFact :: Text
    }
    deriving stock (Eq, Show)


newtype DiscardDraftFactResponse = DiscardDraftFactResponse {responseDiscardedFact :: Text}
    deriving stock (Eq, Show)
