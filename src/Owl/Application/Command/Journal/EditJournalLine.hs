-- | 仕訳下書きの明細の編集（FR-JNL-002）。
module Owl.Application.Command.Journal.EditJournalLine
    ( editJournalLine
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Journal.EditJournalLine
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (resolveLineInput)
import Owl.Application.Port.Resolve.Reference (displayLineIn, resolveLine)
import Owl.Domain.Book (BookCommand (..), BookState, bookLedger)
import Owl.Domain.Ledger.Journal (JournalCommand (..))
import Owl.Domain.Shared.Id (LineId (..))


editJournalLine
    :: CommandEnv
    -> BookState
    -> EditJournalLineRequest
    -> Either AppError (Committed EditJournalLineResponse)
editJournalLine env state request = do
    (line@(LineId entry n), content) <-
        requested
            ( (,)
                <$> resolved (resolveLine (bookLedger state) (elLine request))
                <*> resolveLineInput state (elContent request)
            )
    committed <- commitCommands env state (WriteJournal (EditLine entry n content) :| [])
    pure (respond committed (EditJournalLineResponse . flip displayLineIn line . bookLedger))
