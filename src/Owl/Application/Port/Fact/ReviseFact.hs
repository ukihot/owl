-- | 確定済みの経済的事実の改訂（FR-EVT-006, FR-COR-010）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Fact.ReviseFact
    ( ReviseFactRequest (..)
    , ReviseFactResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (FactContentRequest)


data ReviseFactRequest = ReviseFactRequest
    { rvfFact :: Text
    , rvfContent :: FactContentRequest
    , rvfReason :: Text
    }
    deriving stock (Eq, Show)


data ReviseFactResponse = ReviseFactResponse
    { responseRevisedFact :: Text
    , responseRevision :: Integer
    , responseStaleDecisions :: [Text]
    -- ^ この改訂で根拠が変わり、見直しが必要になった確定済みの判断
    }
    deriving stock (Eq, Show)
