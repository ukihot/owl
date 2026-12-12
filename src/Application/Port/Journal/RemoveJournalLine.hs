-- | 仕訳下書きの明細の削除（FR-JNL-002）：リクエストとレスポンス（Port）。
module Application.Port.Journal.RemoveJournalLine
    ( RemoveJournalLineRequest (..)
    , RemoveJournalLineResponse (..)
    )
where

import Data.Text (Text)


data RemoveJournalLineRequest = RemoveJournalLineRequest {
    -- @JE-xxxxxxxx/n@
    rlLine :: Text
    }
    deriving stock (Eq, Show)


newtype RemoveJournalLineResponse = RemoveJournalLineResponse {responseRemovedLine :: Text}
    deriving stock (Eq, Show)
