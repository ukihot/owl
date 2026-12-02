-- | 証憑の登録（FR-EVD-001, FR-EVD-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Evidence.RegisterEvidence
    ( RegisterEvidenceRequest
    , EvidenceFileRequest (..)
    , RegisterEvidenceResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (EvidenceFileRequest (..))


-- | 証憑のファイル。明細の取込（ImportStatement）と同じ形を使う。
type RegisterEvidenceRequest = EvidenceFileRequest


newtype RegisterEvidenceResponse = RegisterEvidenceResponse {responseEvidence :: Text}
    deriving stock (Eq, Show)
