-- | 仕訳下書きの明細の削除（FR-JNL-002）。明細番号は詰めない。
module Application.Command.Journal.RemoveJournalLine
    ( removeJournalLine
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Journal.RemoveJournalLine
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayLineIn, resolveLine)
import Domain.Book (BookCommand (..), BookState, bookLedger)
import Domain.Ledger.Journal (JournalCommand (..))
import Domain.Shared.Id (LineId (..))


removeJournalLine
    :: CommandEnv
    -> BookState
    -> RemoveJournalLineRequest
    -> Either AppError (Committed RemoveJournalLineResponse)
removeJournalLine env state request = do
    line@(LineId entry n) <- requested (resolved (resolveLine (bookLedger state) (rlLine request)))
    committed <- commitCommands env state (WriteJournal (RemoveLine entry n) :| [])
    pure (respond committed (RemoveJournalLineResponse . flip displayLineIn line . bookLedger))
