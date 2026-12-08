-- | 取引先の内容の変更（FR-MST-004）。識別子は変わらず、過去の記録の参照はそのまま（AC-095, MS3）。
module Owl.Application.Command.Master.ChangeCounterparty
    ( changeCounterparty
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Master.ChangeCounterparty
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (resolveCounterpartyInput)
import Owl.Application.Port.Resolve.Reference (displayCounterpartyIn, resolveCounterparty)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookCounterparties)
import Owl.Domain.Counterparty (CounterpartyCommand (..))


changeCounterparty
    :: CommandEnv
    -> BookState
    -> ChangeCounterpartyRequest
    -> Either AppError (Committed ChangeCounterpartyResponse)
changeCounterparty env state request = do
    (counterparty, content, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveCounterparty (bookCounterparties state) (ccCounterparty request))
                <*> resolveCounterpartyInput (ccContent request)
                <*> resolved (resolveReason "reason" (ccReason request))
            )
    committed <-
        commitCommands env state (WriteCounterparty (ChangeCounterparty counterparty content reason) :| [])
    pure
        ( respond
            committed
            (\s -> ChangeCounterpartyResponse (displayCounterpartyIn (bookCounterparties s) counterparty))
        )
