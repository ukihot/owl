-- | 仕訳の転記（FR-JNL-001）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Journal.PostJournal
    ( PostJournalRequest (..)
    , PostJournalResponse (..)
    )
where

import Data.Text (Text)


data PostJournalRequest = PostJournalRequest
    { pjEntry :: Text
    , pjAcknowledgedDuplicates :: [Text]
    }
    deriving stock (Eq, Show)


newtype PostJournalResponse = PostJournalResponse {responsePostedEntry :: Text}
    deriving stock (Eq, Show)
