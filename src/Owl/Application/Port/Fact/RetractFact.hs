-- | 経済的事実の取下げ（FR-EVT-008）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Fact.RetractFact
    ( RetractFactRequest (..)
    , RetractFactResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data RetractFactRequest = RetractFactRequest
    { rtfKnownOn :: Maybe Day
    , rtfFact :: Text
    , rtfReason :: Text
    }
    deriving stock (Eq, Show)


data RetractFactResponse = RetractFactResponse
    { responseRetractedFact :: Text
    , responseRetractStaleDecisions :: [Text]
    -- ^ この取下げで根拠を失い、見直しが必要になった確定済みの判断
    }
    deriving stock (Eq, Show)
