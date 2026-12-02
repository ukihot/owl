-- | 仕訳下書きへの明細の追加（FR-JNL-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Journal.AddJournalLine
    ( AddJournalLineRequest (..)
    , AddJournalLineResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (LineRequest)


data AddJournalLineRequest = AddJournalLineRequest
    { alEntry :: Text
    , alLine :: LineRequest
    }
    deriving stock (Eq, Show)


newtype AddJournalLineResponse = AddJournalLineResponse {responseAddedLine :: Text}
    deriving stock (Eq, Show)
