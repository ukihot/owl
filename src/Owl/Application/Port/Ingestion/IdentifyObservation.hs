-- | 観測情報と経済的事実の同一性の確認（FR-IMP-009）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Ingestion.IdentifyObservation
    ( IdentifyObservationRequest (..)
    , IdentifyObservationResponse (..)
    )
where

import Data.Text (Text)


data IdentifyObservationRequest = IdentifyObservationRequest
    { ioObservation :: Text
    , ioFact :: Text
    , ioReason :: Text
    }
    deriving stock (Eq, Show)


newtype IdentifyObservationResponse = IdentifyObservationResponse {responseIdentifiedObservation :: Text}
    deriving stock (Eq, Show)
