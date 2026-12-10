-- | 照合差異の説明（FR-REC-005）。差異の種類と理由を残す。
module Application.Command.Reconciliation.JustifyDifference
    ( justifyDifference
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Reconciliation.JustifyDifference
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference
    ( displayReconciliationIn
    , resolveReconciliation
    , resolveStatementItem
    )
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookReconciliation)
import Domain.Reconciliation (ReconciliationCommand (..))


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
