-- | 仕訳下書きへの明細の追加（FR-JNL-002）。追加した明細の参照を返す。
module Application.Command.Journal.AddJournalLine
    ( addJournalLine
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Journal.AddJournalLine
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveLineInput)
import Application.Port.Resolve.Reference (displayLineIn, resolveEntry)
import Domain.Book (BookCommand (..), BookState, bookLedger)
import Domain.Ledger.Journal (JournalCommand (..), findEntry, lineIds)


addJournalLine
    :: CommandEnv
    -> BookState
    -> AddJournalLineRequest
    -> Either AppError (Committed AddJournalLineResponse)
addJournalLine env state request = do
    (entry, line) <-
        requested
            ( (,)
                <$> resolved (resolveEntry (bookLedger state) (alEntry request))
                <*> resolveLineInput state (alLine request)
            )
    committed <- commitCommands env state (WriteJournal (AddLine entry line) :| [])
    -- 明細番号は追記のみで、追加した明細は常に最後の番号になる
    pure $
        respond committed $ \after ->
            AddJournalLineResponse
                ( foldMap
                    (displayLineIn (bookLedger after))
                    (listToMaybe (reverse (foldMap lineIds (findEntry entry (bookLedger after)))))
                )
