-- | 仕訳下書きの破棄（FR-JNL-002）。確定済みの仕訳は取消で直す。
module Owl.Application.Command.Journal.DiscardDraftJournal
    ( discardDraftJournal
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Journal.DiscardDraftJournal
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Owl.Domain.Book (BookCommand (..), BookState, bookLedger)
import Owl.Domain.Ledger.Journal (JournalCommand (..))


discardDraftJournal
    :: CommandEnv
    -> BookState
    -> DiscardDraftJournalRequest
    -> Either AppError (Committed DiscardDraftJournalResponse)
discardDraftJournal env state request = do
    entry <- requested (resolved (resolveEntry ledger (djEntry request)))
    committed <- commitCommands env state (WriteJournal (DiscardDraft entry) :| [])
    -- 破棄した下書きは以後の一覧に現れないので、破棄前の帳簿での表示形式で応答する
    pure (respond committed (const (DiscardDraftJournalResponse (displayEntryIn ledger entry))))
    where
        ledger = bookLedger state
