-- | 仕訳辞書の変更（FR-MST-005）。識別子は変わらず、過去の仕訳は変わらない（MS3）。
module Application.Command.Master.ChangeJournalTemplate
    ( changeJournalTemplate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.ChangeJournalTemplate
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveJournalTemplateInput)
import Application.Port.Resolve.Reference (displayJournalTemplateIn, resolveJournalTemplate)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookJournalTemplates)
import Domain.Master.JournalTemplate (JournalTemplateCommand (..))


changeJournalTemplate
    :: CommandEnv
    -> BookState
    -> ChangeJournalTemplateRequest
    -> Either AppError (Committed ChangeJournalTemplateResponse)
changeJournalTemplate env state request = do
    (template, content, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveJournalTemplate (bookJournalTemplates state) (cjtTemplate request))
                <*> resolveJournalTemplateInput state (cjtContent request)
                <*> resolved (resolveReason "reason" (cjtReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteJournalTemplate (ChangeJournalTemplate template content reason) :| [])
    pure
        ( respond
            committed
            (\s -> ChangeJournalTemplateResponse (displayJournalTemplateIn (bookJournalTemplates s) template))
        )
