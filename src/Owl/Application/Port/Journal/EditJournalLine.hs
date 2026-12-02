-- | 仕訳下書きの明細の編集（FR-JNL-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Journal.EditJournalLine
    ( EditJournalLineRequest (..)
    , EditJournalLineResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (LineRequest)


data EditJournalLineRequest = EditJournalLineRequest
    { elLine :: Text
    -- ^ @JE-xxxxxxxx/n@
    , elContent :: LineRequest
    }
    deriving stock (Eq, Show)


newtype EditJournalLineResponse = EditJournalLineResponse {responseEditedLine :: Text}
    deriving stock (Eq, Show)
