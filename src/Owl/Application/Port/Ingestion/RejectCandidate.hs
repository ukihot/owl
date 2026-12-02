-- | 観測情報の照合候補の却下（FR-IMP-010）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Ingestion.RejectCandidate
    ( RejectCandidateRequest (..)
    , RejectCandidateResponse (..)
    )
where

import Data.Text (Text)


data RejectCandidateRequest = RejectCandidateRequest
    { rjObservation :: Text
    , rjFact :: Text
    , rjReason :: Text
    }
    deriving stock (Eq, Show)


newtype RejectCandidateResponse = RejectCandidateResponse {responseRejectingObservation :: Text}
    deriving stock (Eq, Show)
