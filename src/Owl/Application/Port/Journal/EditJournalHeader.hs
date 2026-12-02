-- | 仕訳下書きの日付・摘要の変更（FR-JNL-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Journal.EditJournalHeader
    ( EditJournalHeaderRequest (..)
    , EditJournalHeaderResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data EditJournalHeaderRequest = EditJournalHeaderRequest
    { ehEntry :: Text
    , ehDate :: Day
    , ehDescription :: Text
    }
    deriving stock (Eq, Show)


newtype EditJournalHeaderResponse = EditJournalHeaderResponse {responseEditedEntry :: Text}
    deriving stock (Eq, Show)
