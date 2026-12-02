-- | 証憑不要・取得不能の宣言（FR-EVD-007, FR-TRC-025）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Evidence.WaiveEvidence
    ( WaiveEvidenceRequest (..)
    , WaiveEvidenceResponse (..)
    )
where

import Data.Text (Text)

import Owl.Domain.Evidence (WaiverKind)


data WaiveEvidenceRequest = WaiveEvidenceRequest
    { weSubject :: Text
    , weKind :: WaiverKind
    , weReason :: Text
    }
    deriving stock (Eq, Show)


newtype WaiveEvidenceResponse = WaiveEvidenceResponse {responseWaiver :: Text}
    deriving stock (Eq, Show)
