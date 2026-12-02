-- | 観測情報の判定の取消（FR-IMP-012）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Ingestion.UnresolveObservation
    ( UnresolveObservationRequest (..)
    , UnresolveObservationResponse (..)
    )
where

import Data.Text (Text)


data UnresolveObservationRequest = UnresolveObservationRequest
    { uoObservation :: Text
    , uoReason :: Text
    }
    deriving stock (Eq, Show)


newtype UnresolveObservationResponse = UnresolveObservationResponse {responseUnresolvedObservation :: Text}
    deriving stock (Eq, Show)
