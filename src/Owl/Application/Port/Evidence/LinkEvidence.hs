-- | 証憑の関連付け（FR-EVD-004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Evidence.LinkEvidence
    ( LinkEvidenceRequest (..)
    , LinkEvidenceResponse (..)
    )
where

import Data.Text (Text)


data LinkEvidenceRequest = LinkEvidenceRequest
    { leSubject :: Text
    , leEvidence :: Text
    , leNote :: Maybe Text
    -- ^ 証憑のどの部分が対象に当たるかなどの注記
    }
    deriving stock (Eq, Show)


newtype LinkEvidenceResponse = LinkEvidenceResponse {responseLink :: Text}
    deriving stock (Eq, Show)
