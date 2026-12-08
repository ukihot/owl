-- | 取引先の登録（FR-MST-004）。
module Owl.Application.Command.Master.RegisterCounterparty
    ( registerCounterparty
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Master.RegisterCounterparty
import Owl.Application.Port.Resolve.Input (resolveCounterpartyInput)
import Owl.Application.Port.Resolve.Reference (displayCounterpartyIn)
import Owl.Domain.Book (BookCommand (..), BookState, bookCounterparties)
import Owl.Domain.Counterparty (CounterpartyCommand (..))


registerCounterparty
    :: CommandEnv
    -> BookState
    -> RegisterCounterpartyRequest
    -> Either AppError (Committed RegisterCounterpartyResponse)
registerCounterparty env state request = do
    content <- requested (resolveCounterpartyInput (rcContent request))
    let
        counterparty = freshId 1 env
    committed <-
        commitCommands env state (WriteCounterparty (RegisterCounterparty counterparty content) :| [])
    pure
        ( respond
            committed
            (\s -> RegisterCounterpartyResponse (displayCounterpartyIn (bookCounterparties s) counterparty))
        )
