-- | 手入力の仕訳下書きの作成（FR-JNL-001, FR-JNL-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Journal.CreateDraftJournal
    ( CreateDraftJournalRequest (..)
    , CreateDraftJournalResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Port.Resolve.Input (LineRequest)
import Owl.Domain.Ledger.Journal (EntryKind)


data CreateDraftJournalRequest = CreateDraftJournalRequest
    { cjKind :: EntryKind
    , cjDate :: Day
    , cjDescription :: Text
    , cjLines :: [LineRequest]
    , cjReason :: Text
    -- ^ 会計判断を経ずに手入力する理由（由来として残る）
    }
    deriving stock (Eq, Show)


newtype CreateDraftJournalResponse = CreateDraftJournalResponse {responseDraftEntry :: Text}
    deriving stock (Eq, Show)
