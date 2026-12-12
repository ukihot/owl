-- | 証憑の取下げ（FR-EVD-006）：リクエストとレスポンス（Port）。
module Application.Port.Evidence.WithdrawEvidence
    ( WithdrawEvidenceRequest (..)
    , WithdrawEvidenceResponse (..)
    )
where

import Data.Text (Text)


data WithdrawEvidenceRequest = WithdrawEvidenceRequest {
    wdEvidence :: Text
    , wdReason :: Text
    }
    deriving stock (Eq, Show)


newtype WithdrawEvidenceResponse = WithdrawEvidenceResponse {responseWithdrawnEvidence :: Text}
    deriving stock (Eq, Show)
