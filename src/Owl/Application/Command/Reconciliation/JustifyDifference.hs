-- | 照合差異の説明（FR-REC-005）。差異の種類と理由を残す。
module Owl.Application.Command.Reconciliation.JustifyDifference
    ( justifyDifference
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Reconciliation.JustifyDifference
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference
    ( displayReconciliationIn
    , resolveReconciliation
    , resolveStatementItem
    )
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookReconciliation)
import Owl.Domain.Reconciliation (ReconciliationCommand (..))


justifyDifference
    :: CommandEnv
    -> BookState
    -> JustifyDifferenceRequest
    -> Either AppError (Committed JustifyDifferenceResponse)
justifyDifference env state request = do
    (reconciliation, item, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveReconciliation (bookReconciliation state) (jdReconciliation request))
                <*> resolved (resolveStatementItem state (jdItem request))
                <*> resolved (resolveReason "reason" (jdReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteReconciliation (JustifyDifference reconciliation item (jdKind request) reason) :| [])
    pure
        ( respond
            committed
            (JustifyDifferenceResponse . flip displayReconciliationIn reconciliation . bookReconciliation)
        )
