-- | 無効化した取引先の再有効化（FR-MST-004）。
module Owl.Application.Command.Master.ReactivateCounterparty
    ( reactivateCounterparty
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Master.ReactivateCounterparty
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayCounterpartyIn, resolveCounterparty)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookCounterparties)
import Owl.Domain.Counterparty (CounterpartyCommand (..))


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
