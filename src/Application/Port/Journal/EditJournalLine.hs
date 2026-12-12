-- | 仕訳下書きの明細の編集（FR-JNL-002）：リクエストとレスポンス（Port）。
module Application.Port.Journal.EditJournalLine
    ( EditJournalLineRequest (..)
    , EditJournalLineResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Input (LineRequest)


data EditJournalLineRequest = EditJournalLineRequest {
    -- @JE-xxxxxxxx/n@
    elLine :: Text
    , elContent :: LineRequest
    }
    deriving stock (Eq, Show)


newtype EditJournalLineResponse = EditJournalLineResponse {responseEditedLine :: Text}
    deriving stock (Eq, Show)
