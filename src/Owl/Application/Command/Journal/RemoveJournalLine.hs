-- | 仕訳下書きの明細の削除（FR-JNL-002）。明細番号は詰めない。
module Owl.Application.Command.Journal.RemoveJournalLine
    ( removeJournalLine
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Journal.RemoveJournalLine
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayLineIn, resolveLine)
import Owl.Domain.Book (BookCommand (..), BookState, bookLedger)
import Owl.Domain.Ledger.Journal (JournalCommand (..))
import Owl.Domain.Shared.Id (LineId (..))


removeJournalLine
    :: CommandEnv
    -> BookState
    -> RemoveJournalLineRequest
    -> Either AppError (Committed RemoveJournalLineResponse)
removeJournalLine env state request = do
    line@(LineId entry n) <- requested (resolved (resolveLine (bookLedger state) (rlLine request)))
    committed <- commitCommands env state (WriteJournal (RemoveLine entry n) :| [])
    pure (respond committed (RemoveJournalLineResponse . flip displayLineIn line . bookLedger))
