-- | 仕訳下書きの日付・摘要の変更（FR-JNL-002）。
module Application.Command.Journal.EditJournalHeader
    ( editJournalHeader
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Journal.EditJournalHeader
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Domain.Book (BookCommand (..), BookState, bookLedger)
import Domain.Ledger.Journal (JournalCommand (..))


editJournalHeader
    :: CommandEnv
    -> BookState
    -> EditJournalHeaderRequest
    -> Either AppError (Committed EditJournalHeaderResponse)
editJournalHeader env state request = do
    entry <- requested (resolved (resolveEntry (bookLedger state) (ehEntry request)))
    committed <-
        commitCommands
            env
            state
            (WriteJournal (EditHeader entry (ehDate request) (ehDescription request)) :| [])
    pure (respond committed (EditJournalHeaderResponse . flip displayEntryIn entry . bookLedger))
