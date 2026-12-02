-- | 証憑の関連付けの解除（FR-EVD-004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Evidence.UnlinkEvidence
    ( UnlinkEvidenceRequest (..)
    , UnlinkEvidenceResponse (..)
    )
where

import Data.Text (Text)


data UnlinkEvidenceRequest = UnlinkEvidenceRequest
    { ulLink :: Text
    , ulReason :: Text
    }
    deriving stock (Eq, Show)


newtype UnlinkEvidenceResponse = UnlinkEvidenceResponse {responseUnlinkedLink :: Text}
    deriving stock (Eq, Show)
