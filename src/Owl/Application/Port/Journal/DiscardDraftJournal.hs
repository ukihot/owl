-- | 仕訳下書きの破棄（FR-JNL-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Journal.DiscardDraftJournal
    ( DiscardDraftJournalRequest (..)
    , DiscardDraftJournalResponse (..)
    )
where

import Data.Text (Text)


data DiscardDraftJournalRequest = DiscardDraftJournalRequest
    { djEntry :: Text
    }
    deriving stock (Eq, Show)


newtype DiscardDraftJournalResponse = DiscardDraftJournalResponse {responseDiscardedEntry :: Text}
    deriving stock (Eq, Show)
