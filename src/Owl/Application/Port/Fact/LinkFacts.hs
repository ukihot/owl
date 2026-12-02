-- | 経済的事実の間の関係の記録（FR-EVT-005）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Fact.LinkFacts
    ( LinkFactsRequest (..)
    , LinkFactsResponse (..)
    )
where

import Data.Text (Text)

import Owl.Domain.Fact (FactRelationKind)


data LinkFactsRequest = LinkFactsRequest
    { lfFrom :: Text
    , lfTo :: Text
    , lfKind :: FactRelationKind
    , lfAmount :: Maybe Integer
    }
    deriving stock (Eq, Show)


newtype LinkFactsResponse = LinkFactsResponse {responseFactLink :: Text}
    deriving stock (Eq, Show)
