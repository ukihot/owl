-- | 仕訳辞書の登録（FR-MST-005）。
module Application.Command.Master.RegisterJournalTemplate
    ( registerJournalTemplate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.RegisterJournalTemplate
import Application.Port.Resolve.Input (resolveJournalTemplateInput)
import Application.Port.Resolve.Reference (displayJournalTemplateIn)
import Domain.Book (BookCommand (..), BookState, bookJournalTemplates)
import Domain.Master.JournalTemplate (JournalTemplateCommand (..))


registerJournalTemplate
    :: CommandEnv
    -> BookState
    -> RegisterJournalTemplateRequest
    -> Either AppError (Committed RegisterJournalTemplateResponse)
registerJournalTemplate env state request = do
    content <- requested (resolveJournalTemplateInput state (rjtContent request))
    let
        template = freshId 1 env
    committed <-
        commitCommands env state (WriteJournalTemplate (RegisterJournalTemplate template content) :| [])
    pure
        ( respond
            committed
            (\s -> RegisterJournalTemplateResponse (displayJournalTemplateIn (bookJournalTemplates s) template))
        )
