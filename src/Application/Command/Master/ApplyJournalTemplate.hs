{- | 仕訳辞書の展開（FR-MST-005、MS8）。

編集可能な下書きを作るだけで、仕訳を確定しない。確定は転記の明示操作で行う。
-}
module Application.Command.Master.ApplyJournalTemplate
    ( applyJournalTemplate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.ApplyJournalTemplate
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEntryIn, resolveJournalTemplate)
import Application.Port.Resolve.Value (resolveAmount, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookJournalTemplates, bookLedger)


applyJournalTemplate
    :: CommandEnv
    -> BookState
    -> ApplyJournalTemplateRequest
    -> Either AppError (Committed ApplyJournalTemplateResponse)
applyJournalTemplate env state request = do
    (template, amounts, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveJournalTemplate (bookJournalTemplates state) (ajtTemplate request))
                <*> traverse (\(n, amount) -> (n,) <$> resolved (resolveAmount amount)) (ajtAmounts request)
                <*> resolved (resolveReason "reason" (ajtReason request))
            )
    let
        entry = freshId 1 env
    committed <-
        commitCommands
            env
            state
            ( ExpandJournalTemplate
                entry
                template
                (ajtDate request)
                (ajtDescription request)
                amounts
                reason
                :| []
            )
    pure (respond committed (ApplyJournalTemplateResponse . flip displayEntryIn entry . bookLedger))
