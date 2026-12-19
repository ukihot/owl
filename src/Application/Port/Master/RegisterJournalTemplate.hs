-- | 仕訳辞書の登録（FR-MST-005）：リクエストとレスポンス（Port）。
module Application.Port.Master.RegisterJournalTemplate
    ( RegisterJournalTemplateRequest (..)
    , RegisterJournalTemplateResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Input (JournalTemplateRequest)


newtype RegisterJournalTemplateRequest = RegisterJournalTemplateRequest {rjtContent :: JournalTemplateRequest}
    deriving stock (Eq, Show)


newtype RegisterJournalTemplateResponse = RegisterJournalTemplateResponse {responseJournalTemplate :: Text}
    deriving stock (Eq, Show)
