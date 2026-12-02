-- | 仕訳下書きの日付・摘要の変更（FR-JNL-002）。
module Owl.Application.Command.Journal.EditJournalHeader
    ( editJournalHeader
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Journal.EditJournalHeader
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Owl.Domain.Book (BookCommand (..), BookState, bookLedger)
import Owl.Domain.Ledger.Journal (JournalCommand (..))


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
