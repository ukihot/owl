-- | 証憑の差替え（FR-EVD-005）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Evidence.SupersedeEvidence
    ( SupersedeEvidenceRequest (..)
    , SupersedeEvidenceResponse (..)
    )
where

import Data.Text (Text)


data SupersedeEvidenceRequest = SupersedeEvidenceRequest
    { seOld :: Text
    , seNew :: Text
    -- ^ 登録済みの新しい証憑
    , seReason :: Text
    }
    deriving stock (Eq, Show)


newtype SupersedeEvidenceResponse = SupersedeEvidenceResponse {responseSupersededEvidence :: Text}
    deriving stock (Eq, Show)
