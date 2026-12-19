-- | 仕訳辞書の使用停止（FR-MST-005）。削除ではなく、過去の記録からの参照は残る（MS4）。
module Application.Command.Master.DeactivateJournalTemplate
    ( deactivateJournalTemplate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.DeactivateJournalTemplate
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayJournalTemplateIn, resolveJournalTemplate)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookJournalTemplates)
import Domain.Master.JournalTemplate (JournalTemplateCommand (..))


deactivateJournalTemplate
    :: CommandEnv
    -> BookState
    -> DeactivateJournalTemplateRequest
    -> Either AppError (Committed DeactivateJournalTemplateResponse)
deactivateJournalTemplate env state request = do
    (template, reason) <-
        requested
            ( (,)
                <$> resolved (resolveJournalTemplate (bookJournalTemplates state) (djtTemplate request))
                <*> resolved (resolveReason "reason" (djtReason request))
            )
    committed <-
        commitCommands env state (WriteJournalTemplate (DeactivateJournalTemplate template reason) :| [])
    pure
        ( respond
            committed
            (\s -> DeactivateJournalTemplateResponse (displayJournalTemplateIn (bookJournalTemplates s) template))
        )
