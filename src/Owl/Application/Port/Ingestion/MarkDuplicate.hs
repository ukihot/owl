-- | 観測情報の重複の確認（FR-IMP-005）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Ingestion.MarkDuplicate
    ( MarkDuplicateRequest (..)
    , MarkDuplicateResponse (..)
    )
where

import Data.Text (Text)


data MarkDuplicateRequest = MarkDuplicateRequest
    { mdObservation :: Text
    , mdOriginal :: Text
    , mdReason :: Text
    }
    deriving stock (Eq, Show)


newtype MarkDuplicateResponse = MarkDuplicateResponse {responseDuplicateObservation :: Text}
    deriving stock (Eq, Show)
