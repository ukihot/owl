-- | 明細と仕訳明細の対応付けの解除（FR-REC-004）。
module Application.Command.Reconciliation.UnpairItems
    ( unpairItems
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Reconciliation.UnpairItems
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference
    ( displayReconciliationIn
    , resolveObservation
    , resolveReconciliation
    )
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookIngestion, bookReconciliation)
import Domain.Reconciliation (ReconciliationCommand (..))


unpairItems
    :: CommandEnv -> BookState -> UnpairItemsRequest -> Either AppError (Committed UnpairItemsResponse)
unpairItems env state request = do
    (reconciliation, observation, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveReconciliation (bookReconciliation state) (unpReconciliation request))
                <*> resolved (resolveObservation (bookIngestion state) (unpObservation request))
                <*> resolved (resolveReason "reason" (unpReason request))
            )
    committed <-
        commitCommands env state (WriteReconciliation (UnpairItems reconciliation observation reason) :| [])
    pure
        ( respond
            committed
            (UnpairItemsResponse . flip displayReconciliationIn reconciliation . bookReconciliation)
        )
