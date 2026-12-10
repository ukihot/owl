-- | 仕訳の転記（FR-JNL-001）。転記してよいかの判断はドメインが行う。
module Application.Command.Journal.PostJournal
    ( postJournal
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Journal.PostJournal
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Domain.Book (BookCommand (..), BookState, bookLedger)

import Domain.Ledger.Journal qualified as Journal


postJournal
    :: CommandEnv -> BookState -> PostJournalRequest -> Either AppError (Committed PostJournalResponse)
postJournal env state request = do
    (entry, acknowledged) <-
        requested
            ( (,)
                <$> resolved (resolveEntry (bookLedger state) (pjEntry request))
                <*> traverse (resolved . resolveEntry (bookLedger state)) (pjAcknowledgedDuplicates request)
            )
    committed <- commitCommands env state (WriteJournal (Journal.Post entry acknowledged) :| [])
    pure (respond committed (\after -> PostJournalResponse (displayEntryIn (bookLedger after) entry)))
