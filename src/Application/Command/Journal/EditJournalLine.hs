-- | 仕訳下書きの明細の編集（FR-JNL-002）。
module Application.Command.Journal.EditJournalLine
    ( editJournalLine
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Journal.EditJournalLine
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveLineInput)
import Application.Port.Resolve.Reference (displayLineIn, resolveLine)
import Domain.Book (BookCommand (..), BookState, bookLedger)
import Domain.Ledger.Journal (JournalCommand (..))
import Domain.Shared.Id (LineId (..))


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
