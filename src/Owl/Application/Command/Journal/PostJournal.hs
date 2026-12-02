-- | 仕訳の転記（FR-JNL-001）。転記してよいかの判断はドメインが行う。
module Owl.Application.Command.Journal.PostJournal
    ( postJournal
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Journal.PostJournal
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Owl.Domain.Book (BookCommand (..), BookState, bookLedger)

import Owl.Domain.Ledger.Journal qualified as Journal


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
