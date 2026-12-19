-- | 仕訳辞書の再開（FR-MST-005）。削除ではなく、過去の記録からの参照は残る（MS4）。
module Application.Command.Master.ReactivateJournalTemplate
    ( reactivateJournalTemplate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.ReactivateJournalTemplate
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayJournalTemplateIn, resolveJournalTemplate)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookJournalTemplates)
import Domain.Master.JournalTemplate (JournalTemplateCommand (..))


reactivateJournalTemplate
    :: CommandEnv
    -> BookState
    -> ReactivateJournalTemplateRequest
    -> Either AppError (Committed ReactivateJournalTemplateResponse)
reactivateJournalTemplate env state request = do
    (template, reason) <-
        requested
            ( (,)
                <$> resolved (resolveJournalTemplate (bookJournalTemplates state) (rjtTemplate request))
                <*> resolved (resolveReason "reason" (rjtReason request))
            )
    committed <-
        commitCommands env state (WriteJournalTemplate (ReactivateJournalTemplate template reason) :| [])
    pure
        ( respond
            committed
            (\s -> ReactivateJournalTemplateResponse (displayJournalTemplateIn (bookJournalTemplates s) template))
        )
