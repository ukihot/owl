-- | 仕訳辞書の変更（FR-MST-005）：リクエストとレスポンス（Port）。
module Application.Port.Master.ChangeJournalTemplate
    ( ChangeJournalTemplateRequest (..)
    , ChangeJournalTemplateResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Input (JournalTemplateRequest)


data ChangeJournalTemplateRequest = ChangeJournalTemplateRequest {
    cjtTemplate :: Text
    , cjtContent :: JournalTemplateRequest
    , cjtReason :: Text
    }
    deriving stock (Eq, Show)


newtype ChangeJournalTemplateResponse = ChangeJournalTemplateResponse {responseChangedJournalTemplate :: Text}
    deriving stock (Eq, Show)
