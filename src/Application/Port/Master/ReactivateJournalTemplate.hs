-- | 仕訳辞書の再開（FR-MST-005）：リクエストとレスポンス（Port）。
module Application.Port.Master.ReactivateJournalTemplate
    ( ReactivateJournalTemplateRequest (..)
    , ReactivateJournalTemplateResponse (..)
    )
where

import Data.Text (Text)


data ReactivateJournalTemplateRequest = ReactivateJournalTemplateRequest {
    rjtTemplate :: Text
    , rjtReason :: Text
    }
    deriving stock (Eq, Show)


newtype ReactivateJournalTemplateResponse = ReactivateJournalTemplateResponse {responseReactivatedJournalTemplate :: Text}
    deriving stock (Eq, Show)
