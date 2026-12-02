-- | 観測情報の対象外の指定（FR-IMP-011）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Ingestion.IgnoreObservation
    ( IgnoreObservationRequest (..)
    , IgnoreObservationResponse (..)
    )
where

import Data.Text (Text)


data IgnoreObservationRequest = IgnoreObservationRequest
    { igObservation :: Text
    , igReason :: Text
    }
    deriving stock (Eq, Show)


newtype IgnoreObservationResponse = IgnoreObservationResponse {responseIgnoredObservation :: Text}
    deriving stock (Eq, Show)
