-- | 仕訳下書きの破棄（FR-JNL-002）。確定済みの仕訳は取消で直す。
module Application.Command.Journal.DiscardDraftJournal
    ( discardDraftJournal
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Journal.DiscardDraftJournal
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Domain.Book (BookCommand (..), BookState, bookLedger)
import Domain.Ledger.Journal (JournalCommand (..))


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
