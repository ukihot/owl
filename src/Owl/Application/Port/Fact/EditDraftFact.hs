-- | 下書きの経済的事実の編集（FR-EVT-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Fact.EditDraftFact
    ( EditDraftFactRequest (..)
    , EditDraftFactResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (FactContentRequest)


data EditDraftFactRequest = EditDraftFactRequest
    { edFact :: Text
    , edContent :: FactContentRequest
    }
    deriving stock (Eq, Show)


newtype EditDraftFactResponse = EditDraftFactResponse {responseEditedFact :: Text}
    deriving stock (Eq, Show)
