-- | 取引先の無効化（FR-MST-004, AC-096）。削除ではなく、過去の記録からの参照は残る（MS4）。
module Owl.Application.Command.Master.DeactivateCounterparty
    ( deactivateCounterparty
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Master.DeactivateCounterparty
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayCounterpartyIn, resolveCounterparty)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookCounterparties)
import Owl.Domain.Counterparty (CounterpartyCommand (..))


deactivateCounterparty
    :: CommandEnv
    -> BookState
    -> DeactivateCounterpartyRequest
    -> Either AppError (Committed DeactivateCounterpartyResponse)
deactivateCounterparty env state request = do
    (counterparty, reason) <-
        requested
            ( (,)
                <$> resolved (resolveCounterparty (bookCounterparties state) (dcCounterparty request))
                <*> resolved (resolveReason "reason" (dcReason request))
            )
    committed <-
        commitCommands env state (WriteCounterparty (DeactivateCounterparty counterparty reason) :| [])
    pure
        ( respond
            committed
            (\s -> DeactivateCounterpartyResponse (displayCounterpartyIn (bookCounterparties s) counterparty))
        )
