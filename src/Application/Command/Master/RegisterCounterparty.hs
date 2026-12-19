-- | 取引先の登録（FR-MST-004）。
module Application.Command.Master.RegisterCounterparty
    ( registerCounterparty
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.RegisterCounterparty
import Application.Port.Resolve.Input (resolveCounterpartyInput)
import Application.Port.Resolve.Reference (displayCounterpartyIn)
import Domain.Book (BookCommand (..), BookState, bookCounterparties)
import Domain.Master.Counterparty (CounterpartyCommand (..))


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
