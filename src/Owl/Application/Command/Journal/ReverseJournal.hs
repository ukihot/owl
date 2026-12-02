{- | 仕訳の取消（FR-COR-001, J10）。

有効な消込がある仕訳は、利用者が明示したときだけ消込も一緒に取り消す。
どちらの経路でも、取り消してよいかの判断はドメインが行う。
-}
module Owl.Application.Command.Journal.ReverseJournal
    ( reverseJournal
    )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Journal.ReverseJournal
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayClearingIn, displayEntryIn, resolveEntry)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookClearing, bookLedger)
import Owl.Domain.Event (DomainEvent (..))

import Owl.Domain.Clearing qualified as Clearing
import Owl.Domain.Correction qualified as Correction
import Owl.Domain.Ledger.Journal qualified as Journal


reverseJournal
    :: CommandEnv
    -> BookState
    -> ReverseJournalRequest
    -> Either AppError (Committed ReverseJournalResponse)
reverseJournal env state request = do
    (entry, reason) <-
        requested
            ( (,)
                <$> resolved (resolveEntry (bookLedger state) (rvEntry request))
                <*> resolved (resolveReason "reason" (rvReason request))
            )
    let
        reversal = freshId 1 env
        command
            | rvCancelClearings request =
                CorrectJournal (Correction.ReverseWithClearings entry reversal (rvDate request) reason)
            | otherwise = WriteJournal (Journal.Reverse entry reversal (rvDate request) reason)
    committed <- commitCommands env state (command :| [])
    let
        cancelled = [i | ClearingEvent (Clearing.ClearingCancelled i _) <- toList (committedEvents committed)]
    pure $
        respond committed $ \after ->
            ReverseJournalResponse
                (displayEntryIn (bookLedger after) reversal)
                (map (displayClearingIn (bookClearing after)) cancelled)
