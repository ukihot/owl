-- | 仕訳辞書の使用停止（FR-MST-005）：リクエストとレスポンス（Port）。
module Application.Port.Master.DeactivateJournalTemplate
    ( DeactivateJournalTemplateRequest (..)
    , DeactivateJournalTemplateResponse (..)
    )
where

import Data.Text (Text)


data DeactivateJournalTemplateRequest = DeactivateJournalTemplateRequest {
    djtTemplate :: Text
    , djtReason :: Text
    }
    deriving stock (Eq, Show)


newtype DeactivateJournalTemplateResponse = DeactivateJournalTemplateResponse {responseDeactivatedJournalTemplate :: Text}
    deriving stock (Eq, Show)
