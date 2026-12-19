-- | 無効化した取引先の再有効化（FR-MST-004）。
module Application.Command.Master.ReactivateCounterparty
    ( reactivateCounterparty
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.ReactivateCounterparty
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayCounterpartyIn, resolveCounterparty)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookCounterparties)
import Domain.Master.Counterparty (CounterpartyCommand (..))


reactivateCounterparty
    :: CommandEnv
    -> BookState
    -> ReactivateCounterpartyRequest
    -> Either AppError (Committed ReactivateCounterpartyResponse)
reactivateCounterparty env state request = do
    (counterparty, reason) <-
        requested
            ( (,)
                <$> resolved (resolveCounterparty (bookCounterparties state) (raCounterparty request))
                <*> resolved (resolveReason "reason" (raReason request))
            )
    committed <-
        commitCommands env state (WriteCounterparty (ReactivateCounterparty counterparty reason) :| [])
    pure
        ( respond
            committed
            (\s -> ReactivateCounterpartyResponse (displayCounterpartyIn (bookCounterparties s) counterparty))
        )
